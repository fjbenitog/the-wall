package wall

import scala.annotation.tailrec

import wall.GameLogic.Input

class GameLogicSuite extends munit.FunSuite {

  private val noInput = Input(left = false, right = false)

  /** A brick far from where the tests move the ball, so the wall is never cleared by accident. */
  private val farBrick = Brick(Board.Width - 100, Brick.Top, 5)

  private def ball(x: Double, y: Double, vx: Double, vy: Double): Ball = Ball(x, y, vx, vy, x, y)

  private def playing(ball: Ball, bricks: Vector[Brick] = Vector(farBrick), lives: Int = 2): Game =
    Game.newGame.copy(phase = Phase.Playing, balls = List(ball), bricks = bricks, lives = lives)

  test("serving: the ball follows the paddle") {
    val (game, sounds) = GameLogic.step(Game.newGame, Input(left = false, right = true))
    assertEquals(game.paddle.x, Paddle.centered.x + Paddle.Speed)
    assertEquals(game.balls.head.x, game.paddle.centerX)
    assertEquals(sounds, Nil)
  }

  test("launch: starts playing with the ball going up") {
    val (game, sounds) = GameLogic.launch(Game.newGame, angle = 0)
    assertEquals(game.phase, Phase.Playing)
    assertEqualsDouble(game.balls.head.vx, 0, 1e-9)
    assertEqualsDouble(game.balls.head.vy, -Ball.StartSpeed, 1e-9)
    assertEquals(sounds, List(Sfx.Launch))
  }

  test("paused: nothing moves") {
    val paused = playing(ball(300, 300, 3, 3)).copy(phase = Phase.Paused)
    assertEquals(GameLogic.step(paused, Input(left = true, right = false)), (paused, Nil))
  }

  test("left wall: the ball bounces to the right") {
    val (game, sounds) = GameLogic.step(playing(ball(3, 300, -3, -2)), noInput)
    assert(game.balls.head.vx > 0)
    assertEquals(sounds, List(Sfx.WallHit))
  }

  test("top wall: the ball bounces down") {
    val (game, sounds) = GameLogic.step(playing(ball(300, Board.HudHeight + 8, 1, -3)), noInput)
    assert(game.balls.head.vy > 0)
    assertEquals(sounds, List(Sfx.WallHit))
  }

  test("paddle centre: the ball goes straight up") {
    val (game, sounds) = GameLogic.step(playing(ball(400, Paddle.Y - Ball.Radius - 1, 0, 4)), noInput)
    assertEqualsDouble(game.balls.head.vx, 0, 1e-9)
    assert(game.balls.head.vy < 0)
    assertEquals(sounds, List(Sfx.PaddleHit))
  }

  test("paddle right side: the ball goes up and to the right") {
    val (game, sounds) = GameLogic.step(playing(ball(440, Paddle.Y - Ball.Radius - 1, 0, 4)), noInput)
    assert(game.balls.head.vx > 0)
    assert(game.balls.head.vy < 0)
    assertEquals(sounds, List(Sfx.PaddleHit))
  }

  test("brick from below: removed, points added, ball goes down") {
    val target         = Brick(Brick.Margin, Brick.Top, 0)
    val start          = playing(ball(50, Brick.Top + Brick.Height + Ball.Radius + 2, 0, -3), Vector(target, farBrick))
    val (game, sounds) = GameLogic.step(start, noInput)
    assertEquals(game.bricks, Vector(farBrick))
    assertEquals(game.score, target.points)
    assert(game.balls.head.vy > 0)
    assertEquals(sounds, List(Sfx.BrickHit))
  }

  test("brick from the side: the ball bounces back horizontally") {
    val target         = Brick(200, Brick.Top, 0) // away from the side walls, with free space on its left
    val start          = playing(ball(target.x - 8, Brick.Top + Brick.Height / 2, 3, 0), Vector(target, farBrick))
    val (game, sounds) = GameLogic.step(start, noInput)
    assert(game.balls.head.vx < 0)
    assertEquals(sounds, List(Sfx.BrickHit))
  }

  test("last breakable brick: the stage is cleared") {
    val target         = Brick(Brick.Margin, Brick.Top, 0)
    val start          = playing(ball(50, Brick.Top + Brick.Height + Ball.Radius + 2, 0, -3), Vector(target))
    val (game, sounds) = GameLogic.step(start, noInput)
    assertEquals(game.phase, Phase.StageCleared)
    assertEquals(sounds, List(Sfx.BrickHit, Sfx.Win))
  }

  // ---- Paddle speed ----

  private def held(frames: Int, input: Input, from: Paddle = Paddle(100)): Paddle =
    Iterator.iterate(from)(_.move(input.direction)).drop(frames).next()

  private val right = Input(left = false, right = true)
  private val left  = Input(left = true, right = false)

  test("holding a key speeds the paddle up, from its normal speed to its max") {
    assertEquals(held(1, right).velocity, Paddle.Speed)
    assertEqualsDouble(held(11, right).velocity, Paddle.Speed + 10 * Paddle.Acceleration, 1e-9)
    assertEquals(held(100, right).velocity, Paddle.MaxSpeed)
    assert(held(30, right).x - 100 > 30 * Paddle.Speed, "holding didn't go further than pressing")
  }

  test("letting go stops the paddle, and the next press starts at normal speed again") {
    val fast = held(50, right)
    assertEquals(fast.move(0).velocity, 0.0)
    assertEquals(fast.move(0).move(1).velocity, Paddle.Speed)
  }

  test("turning starts again from normal speed, so the paddle doesn't slide") {
    assertEquals(held(50, right).move(-1).velocity, -Paddle.Speed)
    assertEquals(held(1, left, held(50, right)).x, held(50, right).x - Paddle.Speed)
  }

  test("a new serve gives a still paddle") {
    val moving = playing(ball(400, Board.Height + 10, 0, 4), lives = 2).copy(paddle = held(50, right))
    val served = Iterator.iterate(moving)(GameLogic.step(_, noInput)._1).drop(1 + Phase.LifeLost.Frames).next()
    assertEquals((served.phase, served.paddle.velocity), (Phase.Serve, 0.0))
  }

  test("ball lost with lives left: one life less, the paddle stays to explode, nothing else moves") {
    val start          = playing(ball(400, Board.Height + 10, 0, 4), lives = 2)
    val (game, sounds) = GameLogic.step(start, noInput)
    assertEquals((game.phase, game.lives, game.balls), (Phase.LifeLost(0), 1, Nil))
    assertEquals(game.paddle, start.paddle)
    assertEquals(sounds, List(Sfx.LifeLost))
    val (later, _)     = GameLogic.step(game, Input(left = true, right = false))
    assertEquals((later.phase, later.paddle), (Phase.LifeLost(1), start.paddle))
  }

  test("after the life-lost animation the spare paddle is in place and the game serves again") {
    val lost           = playing(ball(400, Board.Height + 10, 0, 4), lives = 2).copy(phase = Phase.LifeLost(Phase.LifeLost.Frames - 1))
    val (game, sounds) = GameLogic.step(lost, noInput)
    assertEquals(game.phase, Phase.Serve)
    assertEquals(game.balls, List(Ball.onPaddle(game.paddle)))
    assertEquals(sounds, List(Sfx.Respawn))
  }

  test("ball lost on the last life: the paddle explodes, then game over") {
    val (lost, sounds) = GameLogic.step(playing(ball(400, Board.Height + 10, 0, 4), lives = 1), noInput)
    assertEquals((lost.phase, lost.lives, lost.balls), (Phase.LifeLost(0), 0, Nil))
    assertEquals(sounds, List(Sfx.LifeLost))
    val frames         = Iterator.iterate((lost, List.empty[Sfx])) { case (g, _) => GameLogic.step(g, noInput) }.drop(1)
    val (over, end)    = frames.drop(Phase.LifeLost.ExplosionFrames - 1).next()
    assertEquals(over.phase, Phase.GameOver)
    assertEquals(end, List(Sfx.GameOver))
  }

  test("unbreakable brick: the ball bounces, the brick stays, no points") {
    val steel          = Brick(200, Brick.Top, 0, Strength.Unbreakable)
    val start          = playing(ball(230, Brick.Top + Brick.Height + Ball.Radius + 2, 0, -3), Vector(steel, farBrick))
    val (game, sounds) = GameLogic.step(start, noInput)
    assertEquals(game.bricks, Vector(steel, farBrick))
    assertEquals(game.score, 0)
    assert(game.balls.head.vy > 0)
    assertEquals(sounds, List(Sfx.Clank))
  }

  test("only unbreakable bricks left: the stage is cleared") {
    val steel          = Brick(200, Brick.Top, 0, Strength.Unbreakable)
    val last           = Brick(Brick.Margin, Brick.Top, 0)
    val start          = playing(ball(30, Brick.Top + Brick.Height + Ball.Radius + 2, 0, -3), Vector(steel, last))
    val (game, _)      = GameLogic.step(start, noInput)
    assertEquals(game.phase, Phase.StageCleared)
  }

  test("tough brick: cracks on the first hits, breaks on the last one, worth one brick per hit") {
    val tough = Brick(200, Brick.Top, 0, Strength.tough(3))

    def hitFromBelow(bricks: Vector[Brick]): (Game, List[Sfx]) =
      GameLogic.step(playing(ball(230, Brick.Top + Brick.Height + Ball.Radius + 2, 0, -3), bricks :+ farBrick), noInput)

    val (once, s1)  = hitFromBelow(Vector(tough))
    val (twice, s2) = hitFromBelow(once.bricks.take(1))
    val (thrice, s3) = hitFromBelow(twice.bricks.take(1))
    assertEquals(once.bricks.head.strength, Strength.Hits(2, 3))
    assertEquals(twice.bricks.head.strength, Strength.Hits(1, 3))
    assertEquals(thrice.bricks, Vector(farBrick))
    assertEquals((s1, s2, s3), (List(Sfx.Crack), List(Sfx.Crack), List(Sfx.BrickHit)))
    assertEquals(thrice.score, 3 * Brick(200, Brick.Top, 0).points)
  }

  test("inside corner of two bricks: the ball comes back out instead of drilling on") {
    // The case the review found: one brick above, one to the left, the ball going up-left into the corner.
    // It touches both walls of the corner, so both may break, but like any inside corner it must come back
    // out reversed on both axes (down and to the right), not keep going up into the wall.
    val above     = Brick(241.2, 228, 3)
    val left      = Brick(160.8, 254, 4)
    val start     = playing(Ball(246.53, 259.74, -3.81, -7.33, 247.81, 262.18), Vector(above, left, farBrick))
    val (game, _) = GameLogic.step(start, noInput)
    assert(game.balls.head.vy > 0 && game.balls.head.vx > 0, s"not reflected out of the corner: ${game.balls.head}")
    assert(!game.bricks.exists(_.touches(game.balls.head)), s"ended inside a brick: ${game.balls.head}")
  }

  test("a ball hitting a steel corner while moving away on one axis still bounces and moves on") {
    // Stage 2 froze here: steel corner up-right of the ball, ball going up-left.
    val steel     = Brick(241.2, 228, 3, Strength.Unbreakable)
    val start     = playing(ball(237, 257, -3.09, -10.56), Vector(steel, farBrick))
    val frames    = Iterator.iterate(start)(game => GameLogic.step(game, noInput)._1).take(30).toList
    assert(frames.map(_.balls).distinct.size == 30, "the ball stopped moving")
  }

  test("a ball trapped against steel bricks never ends up inside one") {
    val steelRow = Vector.tabulate(Brick.Columns)(column => Brick.at(2, column, Strength.Unbreakable))
    val start    = playing(ball(400, Brick.Top + 3 * (Brick.Height + Brick.Gap) + Ball.Radius + 1, 6, -8), steelRow :+ farBrick)
    val frames   = Iterator.iterate(start)(game => GameLogic.step(game, noInput)._1).take(600).toList
    assert(frames.forall(game => !game.bricks.exists(b => b.isUnbreakable && game.balls.exists(b.touches))))
  }

  test("a ball looping off walls and steel gets nudged onto a different path") {
    val (nudged, _) = GameLogic.step(playing(ball(3, 400, -3, -2).copy(idleBounces = 9)), noInput)
    val (plain, _)  = GameLogic.step(playing(ball(3, 400, -3, -2)), noInput)
    val (n, p)      = (nudged.balls.head, plain.balls.head)
    assertEquals(n.idleBounces, 0)
    assertEquals(p.idleBounces, 1)
    assert(n.vx != p.vx || n.vy != p.vy)
    assertEqualsDouble(n.speed, p.speed, 1e-9)
  }

  test("touching the paddle or a breakable brick resets the loop counter") {
    val (game, _) = GameLogic.step(playing(ball(400, Paddle.Y - Ball.Radius - 1, 0, 4).copy(idleBounces = 7)), noInput)
    assertEquals(game.balls.head.idleBounces, 0)
  }

  // 27 had a pocket where the ball looped for ever between the side wall and two steel bricks.
  ((1 to 12) ++ List(27, 36)).foreach { stage =>
    test(s"stage $stage can always be cleared: the ball never gets stuck") {
      val bricks        = Stage.layout(stage)
      val start         = Game.newGame.copy(bricks = bricks, lives = 1000, stage = stage)
      val (launched, _) = GameLogic.launch(start, angle = 0.3)
      val (end, sounds) = autopilot(launched, Nil, framesLeft = 1500000)
      assertEquals(end.phase, Phase.StageCleared)
      assertEquals(end.score, bricks.map(_.points).sum)
      assertEquals(sounds.count(_ == Sfx.BrickHit), bricks.count(!_.isUnbreakable))
    }
  }

  /**
   * Keeps the paddle under the ball until the stage ends. Like a player, it varies where the ball lands on the
   * paddle after every return, so it doesn't repeat one path for ever (a fixed aim can loop between the paddle
   * and a steel brick, stage 11). It isn't a perfect player either (the paddle is slower than a fast ball), so after a
   * miss it serves again: these tests are about every stage being clearable, not about never missing.
   */
  @tailrec
  private def autopilot(game: Game, sounds: List[Sfx], framesLeft: Int, returns: Int = 0): (Game, List[Sfx]) =
    game.phase match {
      case _ if framesLeft == 0 => (game, sounds)
      case Phase.Serve =>
        val (relaunched, more) = GameLogic.launch(game, angle = 0.3)
        autopilot(relaunched, more ++ sounds, framesLeft - 1, returns)
      case Phase.LifeLost(_) =>
        val (next, more) = GameLogic.step(game, Input(left = false, right = false))
        autopilot(next, more ++ sounds, framesLeft - 1, returns)
      case Phase.Playing =>
        val target       = game.balls.head.x + aim(returns)
        val input        = Input(left = target < game.paddle.centerX, right = target > game.paddle.centerX)
        val (next, more) = GameLogic.step(game, input)
        autopilot(next, more ++ sounds, framesLeft - 1, returns + more.count(_ == Sfx.PaddleHit))
      case _ => (game, sounds)
    }

  /**
   * Where the paddle centre goes relative to the ball, from -48 to +48 px, in a scrambled order that only
   * repeats every 97 returns. A short cycle of aims made the robot repeat the same few paths, missing bricks
   * that need a precise angle (stage 36).
   */
  private def aim(returns: Int): Double = (((returns * 7919L + 13) % 97) - 48).toDouble
}
