package wall

import scala.annotation.tailrec

import scala.swing.event.Key

import wall.GameLogic.Input

class PowerUpSuite extends munit.FunSuite {

  private val noInput = Input(left = false, right = false)

  /** A brick far from where the tests move the balls, so the wall is never cleared by accident. */
  private val farBrick = Brick(Board.Width - 100, Brick.Top, 5)

  private def ball(x: Double, y: Double, vx: Double, vy: Double): Ball = Ball(x, y, vx, vy, x, y)

  /** A ball high above the paddle, going nowhere near anything for a while. */
  private val floating = ball(400, 400, 0, -1)

  private def playing(balls: List[Ball] = List(floating), bricks: Vector[Brick] = Vector(farBrick)): Game =
    Game.newGame.copy(phase = Phase.Playing, balls = balls, bricks = bricks, lives = 3)

  private def run(game: Game, frames: Int, input: Input = noInput): (Game, List[Sfx]) =
    (1 to frames).foldLeft((game, List.empty[Sfx])) { case ((g, sounds), _) =>
      val (next, more) = GameLogic.step(g, input)
      (next, sounds ++ more)
    }

  // ---- Bonus bricks ----

  test("every stage hides 0-1 laser, 1-2 sticky, 1 multi-ball and 1-2 longer paddle, never in steel") {
    val stages = (1 to 50).map(stage => Stage.withBonuses(stage, Stage.layout(stage)))
    stages.foreach { bricks =>
      val hidden = bricks.flatMap(_.bonus)
      Stage.Bonuses.foreach { case (powerUp, min, max) =>
        val count = hidden.count(_ == powerUp)
        assert(count >= min && count <= max, s"$powerUp: $count")
      }
      assert(bricks.filter(_.isUnbreakable).forall(_.bonus.isEmpty))
    }
    assertEquals(stages.flatMap(_.flatMap(_.bonus)).toSet, PowerUp.all.toSet)
    assertEquals(Stage.withBonuses(5, Stage.layout(5)), Stage.withBonuses(5, Stage.layout(5)))
  }

  test("a new game's bricks hide power-ups") {
    assert(Game.newGame.bricks.exists(_.bonus.isDefined))
  }

  test("breaking a bonus brick drops its capsule from the brick's centre") {
    val brick     = Brick(380, 300, 3, bonus = Some(PowerUp.Laser))
    val start     = playing(List(ball(400, 300 + Brick.Height + Ball.Radius + 2, 0, -3)), Vector(brick, farBrick))
    val (game, _) = GameLogic.step(start, noInput)
    assertEquals(game.bricks, Vector(farBrick))
    assertEquals(game.capsules.map(c => (c.powerUp, c.x)), List((PowerUp.Laser, brick.centerX)))
  }

  test("a tough bonus brick only drops its capsule when it breaks") {
    val brick     = Brick(380, 300, 3, Strength.tough(2), Some(PowerUp.Sticky))
    val start     = playing(List(ball(400, 300 + Brick.Height + Ball.Radius + 2, 0, -3)), Vector(brick, farBrick))
    val (game, _) = GameLogic.step(start, noInput)
    assertEquals(game.capsules, Nil)
    assertEquals(game.bricks.head.bonus, Some(PowerUp.Sticky))
  }

  // ---- Capsules ----

  test("a capsule falls; the paddle catches it and gets its power") {
    val start          = playing().copy(capsules = List(Capsule(PowerUp.Laser, Paddle.centered.centerX, Paddle.Y - 20)))
    val (game, sounds) = run(start, 10)
    assertEquals(game.capsules, Nil)
    assertEquals(game.power, Some(PowerUp.Laser))
    assertEquals(sounds, List(Sfx.PowerUp))
  }

  test("a capsule the paddle misses falls out and is gone") {
    val start     = playing().copy(capsules = List(Capsule(PowerUp.Laser, 30, Paddle.Y - 20)))
    val (game, _) = run(start, 40)
    assertEquals(game.capsules, Nil)
    assertEquals(game.power, None)
  }

  test("a new paddle power replaces the old one") {
    val start     = playing().copy(power = Some(PowerUp.Laser), capsules = List(Capsule(PowerUp.Sticky, Paddle.centered.centerX, Paddle.Y - 2)))
    val (game, _) = GameLogic.step(start, noInput)
    assertEquals(game.power, Some(PowerUp.Sticky))
  }

  test("only one power-up at a time: multi-ball cancels the laser") {
    val start     = playing().copy(power = Some(PowerUp.Laser), capsules = List(Capsule(PowerUp.MultiBall, Paddle.centered.centerX, Paddle.Y - 2)))
    val (game, _) = GameLogic.step(start, noInput)
    assertEquals(game.power, None)
    assertEquals(game.balls.size, 5)
  }

  test("cancelling sticky releases the balls resting on the paddle") {
    val stuck     = Ball.at(Paddle.centered.x + 70).copy(vx = 1, vy = 4, stuck = Some(70.0))
    val start     = playing(List(stuck)).copy(power = Some(PowerUp.Sticky), capsules = List(Capsule(PowerUp.Laser, Paddle.centered.x + 20, Paddle.Y - 2)))
    val (game, _) = GameLogic.step(start, noInput)
    assertEquals(game.power, Some(PowerUp.Laser))
    assert(!game.balls.head.isStuck)
    assert(game.balls.head.vy < 0)
  }

  // ---- Longer paddle ----

  test("longer paddle: 1.5 times as long around the same centre, normal again when another power-up comes") {
    val start      = playing().copy(capsules = List(Capsule(PowerUp.Wide, Paddle.centered.centerX, Paddle.Y - 2)))
    val (wide, _)  = GameLogic.step(start, noInput)
    assertEquals(wide.paddle.width, Paddle.WideWidth)
    assertEquals(wide.paddle.centerX, Paddle.centered.centerX)
    val (back, _)  = GameLogic.step(wide.copy(capsules = List(Capsule(PowerUp.Laser, wide.paddle.centerX, Paddle.Y - 2))), noInput)
    assertEquals(back.paddle.width, Paddle.Width)
    assertEquals(back.paddle.centerX, wide.paddle.centerX)
  }

  test("longer paddle: stays inside the board at the edge, and reaches the wall") {
    val atEdge    = playing().copy(paddle = Paddle(Board.Width - Paddle.Width), capsules = List(Capsule(PowerUp.Wide, Board.Width - 40, Paddle.Y - 2)))
    val (wide, _) = GameLogic.step(atEdge, noInput)
    assertEquals(wide.paddle.x + wide.paddle.width, Board.Width.toDouble)
    val (moved, _) = run(wide, 30, Input(left = false, right = true))
    assertEquals(moved.paddle.x + moved.paddle.width, Board.Width.toDouble)
  }

  test("longer paddle: catches a ball where a normal one would miss it") {
    val outside   = ball(Paddle.centered.x + Paddle.Width + 15, Paddle.Y - Ball.Radius - 1, 0, 4)
    val (normal, _) = GameLogic.step(playing(List(outside)), noInput)
    val (wide, _)   = GameLogic.step(playing(List(outside)).copy(power = Some(PowerUp.Wide), paddle = Paddle.centered.resized(Paddle.WideWidth)), noInput)
    assert(normal.balls.head.vy > 0)
    assert(wide.balls.head.vy < 0)
  }

  test("losing a life: the wide paddle explodes as it is, and the spare that lands is a normal one") {
    val wide      = playing(List(ball(30, Board.Height + 10, 0, 4))).copy(power = Some(PowerUp.Wide), paddle = Paddle.centered.resized(Paddle.WideWidth))
    val (lost, _) = GameLogic.step(wide, noInput)
    assertEquals((lost.paddle.width, lost.power), (Paddle.WideWidth, None))
    val served    = Iterator.iterate(lost)(GameLogic.step(_, noInput)._1).drop(Phase.LifeLost.Frames).next()
    assertEquals((served.phase, served.paddle.width), (Phase.Serve, Paddle.Width))
  }

  // ---- Multi-ball ----

  test("multi-ball: every ball splits into five, same speed, different directions") {
    val start     = playing(List(ball(400, 400, 3, -4))).copy(capsules = List(Capsule(PowerUp.MultiBall, Paddle.centered.centerX, Paddle.Y - 2)))
    val (game, _) = GameLogic.step(start, noInput)
    assertEquals(game.balls.size, 5)
    assertEquals(game.balls.map(_.direction).distinct.size, 5)
    game.balls.foreach(b => assertEqualsDouble(b.speed, 5, 1e-9))
    assertEquals(game.power, None)
  }

  test("multi-ball never makes more than 15 balls") {
    val five      = List.tabulate(5)(i => ball(200 + i * 50, 400, 0, -3))
    val start     = playing(five).copy(capsules = List(Capsule(PowerUp.MultiBall, Paddle.centered.centerX, Paddle.Y - 2)))
    val (game, _) = GameLogic.step(start, noInput)
    assertEquals(game.balls.size, 15)
  }

  test("losing one of several balls costs nothing; losing the last costs a life and the power-up") {
    val falling        = ball(30, Board.Height + 10, 0, 4)
    val (several, s1)  = GameLogic.step(playing(List(falling, floating)).copy(power = Some(PowerUp.Laser)), noInput)
    assertEquals((several.balls.size, several.lives, several.phase, several.power), (1, 3, Phase.Playing, Some(PowerUp.Laser)))
    assertEquals(s1, Nil)
    val withCapsule    = playing(List(falling)).copy(power = Some(PowerUp.Laser), capsules = List(Capsule(PowerUp.MultiBall, 30, 300)))
    val (last, s2)     = GameLogic.step(withCapsule, noInput)
    assertEquals((last.lives, last.phase, last.power, last.capsules, last.balls), (2, Phase.LifeLost(0), None, Nil, Nil))
    assertEquals(s2, List(Sfx.LifeLost))
  }

  // ---- Sticky ----

  private val landing = ball(Paddle.centered.x + 80, Paddle.Y - Ball.Radius - 1, 1, 4)

  test("sticky: a ball landing on the paddle stays where it landed and moves with the paddle") {
    val (stuck, sounds) = GameLogic.step(playing(List(landing)).copy(power = Some(PowerUp.Sticky)), noInput)
    assert(stuck.balls.head.isStuck)
    assertEquals(sounds, List(Sfx.PaddleHit))
    val (moved, _) = run(stuck, 5, Input(left = true, right = false))
    assertEqualsDouble(moved.balls.head.x - moved.paddle.x, stuck.balls.head.x - stuck.paddle.x, 1e-9)
    assertEquals(moved.balls.head.y, stuck.balls.head.y)
  }

  test("sticky: SPACE releases the ball upwards, angled by where it sits on the paddle") {
    val (stuck, _)         = GameLogic.step(playing(List(landing)).copy(power = Some(PowerUp.Sticky)), noInput)
    val (released, sounds) = GameLogic.action(stuck)
    val b                  = released.balls.head
    assert(!b.isStuck)
    assert(b.vy < 0 && b.vx > 0, b) // right of centre: up and to the right
    assertEquals(sounds, List(Sfx.Launch))
  }

  test("without sticky the ball bounces off the paddle as always") {
    val (game, _) = GameLogic.step(playing(List(landing)), noInput)
    assert(!game.balls.head.isStuck)
    assert(game.balls.head.vy < 0)
  }

  // ---- Laser ----

  test("laser: SPACE fires one bullet from each cannon, and not again while they fly") {
    val armed           = playing().copy(power = Some(PowerUp.Laser))
    val (fired, sounds) = GameLogic.action(armed)
    assertEquals(fired.bullets.size, 2)
    assertEquals(sounds, List(Sfx.Laser))
    assertEquals(GameLogic.action(fired), (fired, Nil))
  }

  test("laser: a bullet breaks the first brick above it and is gone") {
    val target         = Brick(Paddle.centered.x, 300, 3) // above the left cannon only: the right bullet flies on
    val (fired, _)     = GameLogic.action(playing(bricks = Vector(target, farBrick)).copy(power = Some(PowerUp.Laser)))
    val (game, sounds) = run(fired, 60)
    assertEquals(game.bricks, Vector(farBrick))
    assertEquals(game.bullets, Nil)
    assertEquals(sounds, List(Sfx.BrickHit))
  }

  test("laser: steel stops bullets; a bullet that hits nothing leaves at the top") {
    val steel          = Brick(Paddle.centered.x, 300, 3, Strength.Unbreakable)
    val (fired, _)     = GameLogic.action(playing(bricks = Vector(steel, farBrick)).copy(power = Some(PowerUp.Laser)))
    val (game, sounds) = run(fired, 60)
    assertEquals(game.bricks, Vector(steel, farBrick))
    assertEquals(game.bullets, Nil)
    assertEquals(sounds, List(Sfx.Clank))
  }

  test("SPACE does nothing without a power-up") {
    val game = playing()
    assertEquals(GameLogic.action(game), (game, Nil))
  }

  test("SPACE while playing reaches the game: the laser fires") {
    val world = World.init(KeyBindings.Default).copy(screen = Screen.InGame, game = playing().copy(power = Some(PowerUp.Laser)))
    val (fired, effects) = World.update(Event.KeyDown(Key.Space)).run(world).value
    assertEquals(fired.game.bullets.size, 2)
    assertEquals(effects, List(Effect.Play(Sfx.Laser)))
  }

  // ---- All together ----

  // Real stages with their power-ups: multi-ball, sticky and laser all get caught and used on the way.
  (1 to 6).foreach { stage =>
    test(s"stage $stage with power-ups can be cleared, and every brick is scored once") {
      val start         = Game.newGame.copy(stage = stage, bricks = Stage.withBonuses(stage, Stage.layout(stage)), lives = 1000)
      val (end, sounds) = autopilot(start, Nil, framesLeft = 1500000)
      assertEquals(end.phase, Phase.StageCleared)
      assertEquals(end.score, start.bricks.map(_.points).sum)
      assertEquals(sounds.count(_ == Sfx.BrickHit), start.bricks.count(!_.isUnbreakable))
      assert(sounds.contains(Sfx.PowerUp), "no power-up was caught")
    }
  }

  /**
   * Plays like a simple player: follows the lowest falling ball (or a capsule when no ball is coming down),
   * presses SPACE whenever it would do something (release stuck balls, fire the laser), and serves again
   * after losing a life.
   */
  @tailrec
  private def autopilot(game: Game, sounds: List[Sfx], framesLeft: Int, frame: Int = 0): (Game, List[Sfx]) =
    game.phase match {
      case _ if framesLeft == 0 => (game, sounds)
      case Phase.Serve =>
        val (launched, more) = GameLogic.launch(game, angle = 0.1 + (frame % 7) * 0.05)
        autopilot(launched, sounds ++ more, framesLeft - 1, frame + 1)
      case Phase.Playing =>
        val (acted, fired) = GameLogic.action(game)
        val target         = targetX(acted) + ((frame / 97) % 9 - 4) * 10.0
        val input          = Input(left = target < acted.paddle.centerX - 4, right = target > acted.paddle.centerX + 4)
        val (next, more)   = GameLogic.step(acted, input)
        autopilot(next, sounds ++ fired ++ more, framesLeft - 1, frame + 1)
      case Phase.LifeLost(_) =>
        val (next, more) = GameLogic.step(game, noInput)
        autopilot(next, sounds ++ more, framesLeft - 1, frame + 1)
      case _ => (game, sounds)
    }

  private def targetX(game: Game): Double = {
    val falling = game.balls.filter(b => !b.isStuck && b.vy > 0)
    if (falling.nonEmpty) falling.maxBy(_.y).x
    else game.capsules.maxByOption(_.y).map(_.x).getOrElse(game.balls.head.x)
  }
}
