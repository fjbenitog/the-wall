package wall

import scala.swing.event.Key

import wall.Shape._

class RendererSuite extends munit.FunSuite {

  private val keys = KeyBindings(Key.A, Key.D)

  private def scene(game: Game, keys: KeyBindings): List[Shape] = Renderer.view(World.init(keys).copy(screen = Screen.InGame, game = game))

  private def texts(shapes: List[Shape]): List[String] =
    shapes.collect {
      case Text(text, _, _, _, _)      => text
      case CenteredText(text, _, _, _) => text
    }

  private def rects(shapes: List[Shape]): Int = shapes.count(_.isInstanceOf[Rect])
  private def ovals(shapes: List[Shape]): Int = shapes.count(_.isInstanceOf[Oval])
  private def roundRects(shapes: List[Shape]): Int = shapes.count(_.isInstanceOf[RoundRect])

  test("title screen shows the current movement keys") {
    assert(texts(Renderer.view(World.init(keys))).exists(_.contains("Move: A / D")))
  }

  test("HUD shows the score with leading zeros") {
    val game = Game.newGame.copy(score = 120)
    assert(texts(scene(game, keys)).contains("SCORE 00120"))
  }

  test("only the remaining bricks are drawn, 5 rects each") {
    val full  = Game.newGame
    val empty = full.copy(bricks = Vector.empty)
    assertEquals(rects(scene(full, keys)) - rects(scene(empty, keys)), 5 * Stage.layout(1).size)
  }

  test("the HUD shows the spare paddles (lives minus the one in play), ball while playing, no ball after game over") {
    // Compared screen against screen: the paddle and capsules are round rects too.
    val playing = Game.newGame.copy(phase = Phase.Playing)
    assertEquals(roundRects(scene(playing, keys)) - roundRects(scene(playing.copy(lives = 1), keys)), playing.lives - 1)
    assertEquals(roundRects(scene(playing.copy(lives = 1), keys)), roundRects(scene(playing.copy(lives = 0), keys)))
    assertEquals(ovals(scene(playing, keys)) - ovals(scene(playing.copy(phase = Phase.GameOver), keys)), 2) // the ball
  }

  test("losing a life: the paddle explodes, then the spare one flies from the HUD to the new paddle's place") {
    val lost    = Game.newGame.copy(phase = Phase.LifeLost(0), lives = 2, balls = Nil)
    val newOne  = lost.serving.paddle
    val landed  = RoundRect(newOne.x.toInt, Paddle.Y.toInt, Paddle.Width.toInt, Paddle.Height.toInt, 12, _: Fill)
    def at(frame: Int): List[Shape] = scene(lost.copy(phase = Phase.LifeLost(frame)), keys)
    assert(rects(at(0)) > rects(at(Phase.LifeLost.ExplosionFrames)), "no pieces flying at the start")
    assertEquals(rects(at(Phase.LifeLost.ExplosionFrames)), rects(scene(lost.serving, keys)), "pieces left after the explosion")
    assertEquals(roundRects(at(Phase.LifeLost.FlightEnd)), roundRects(scene(lost.serving, keys)), "spare in the HUD and on the board")
    assert(at(0).contains(RoundRect(Board.Width - 120 + 1 * 38, 20, 30, 8, 7, landedFill(at(0)))), "last spare not waiting in its HUD slot")
    assert(at(Phase.LifeLost.FlightEnd).contains(landed(landedFill(at(0)))), "spare not landed where the new paddle goes")
  }

  test("losing the last life: the paddle explodes, and no spare flies in") {
    val last = Game.newGame.copy(phase = Phase.LifeLost(0), lives = 0, balls = Nil)
    def at(frame: Int): List[Shape] = scene(last.copy(phase = Phase.LifeLost(frame)), keys)
    assert(rects(at(0)) > rects(at(Phase.LifeLost.ExplosionFrames)), "no pieces flying")
    val playing = scene(last.copy(phase = Phase.Playing), keys) // the paddle in play, no spares in the HUD
    assertEquals(roundRects(at(Phase.LifeLost.FlightEnd)), roundRects(playing) - 1, "a spare appeared")
    val over    = scene(last.copy(phase = Phase.GameOver), keys)
    // Same count as while playing: the paddle is gone and the GAME OVER panel (also a round rect) is there.
    assertEquals(roundRects(over), roundRects(playing), "a paddle after game over")
  }

  /** The paddle's fill, as the HUD lives use it. */
  private def landedFill(shapes: List[Shape]): Fill =
    shapes.collectFirst { case RoundRect(_, 20, 30, 8, _, fill) => fill }.get

  test("paused shows the pause message, playing shows no overlay text") {
    val playing = Game.newGame.copy(phase = Phase.Playing)
    assert(texts(scene(playing.copy(phase = Phase.Paused), keys)).contains("PAUSED"))
    assertEquals(texts(scene(playing, keys)).filterNot(t => t.startsWith("SCORE") || t.startsWith("STAGE") || t == "LIVES"), Nil)
  }

  test("redefine screen shows the error when there is one") {
    val world = World.init(keys).copy(screen = Screen.RedefineKeys(Some(Key.A), Some("RIGHT must be different from LEFT")))
    val shown = texts(Renderer.view(world))
    assert(shown.contains("LEFT = A.  Now press the key for RIGHT"))
    assert(shown.contains("RIGHT must be different from LEFT"))
  }

  test("tough bricks show one more crack for every hit taken") {
    def lines(strength: Strength): Int =
      scene(Game.newGame.copy(bricks = Vector(Brick(200, Brick.Top, 0, strength))), keys).count(_.isInstanceOf[Line])
    val hudLines = lines(Strength.Normal) // the HUD separator
    val fresh    = lines(Strength.Hits(3, 3))
    val oneHit   = lines(Strength.Hits(2, 3))
    val twoHits  = lines(Strength.Hits(1, 3))
    assert(fresh > hudLines, "a tough brick has a frame")
    assert(oneHit > fresh && twoHits > oneHit, s"$fresh, $oneHit, $twoHits")
  }

  test("unbreakable bricks have rivets") {
    val steel = scene(Game.newGame.copy(bricks = Vector(Brick(200, Brick.Top, 0, Strength.Unbreakable))), keys)
    val plain = scene(Game.newGame.copy(bricks = Vector(Brick(200, Brick.Top, 0))), keys)
    assertEquals(ovals(steel) - ovals(plain), 4)
  }

  test("HUD shows the stage, stage cleared screen offers the next one") {
    val cleared = Game.newGame.copy(phase = Phase.StageCleared, stage = 3)
    val shown   = texts(scene(cleared, keys))
    assert(shown.contains("STAGE 3"))
    assert(shown.contains("STAGE 3 CLEAR!"))
    assert(shown.contains("SPACE for stage 4"))
  }

  test("serving shows the stage number and its city") {
    val serving = Game.newGame.copy(stage = 2, bricks = Stage.layout(2))
    assert(texts(scene(serving, keys)).contains("STAGE 2 - PARIS"))
  }

  test("back door: with showBonuses each bonus brick shows its power-up's letter, hidden otherwise") {
    val game   = Game.newGame.copy(bricks = Vector(Brick(0, Brick.Top, 0, bonus = Some(PowerUp.Wide)), Brick(100, Brick.Top, 0)))
    val world  = World.init(keys).copy(game = game)
    assert(texts(Renderer.view(world.copy(showBonuses = true))).contains("E"))
    assert(!texts(Renderer.view(world)).contains("E"))
  }

  test("each stage draws its city behind everything else") {
    val stage4 = scene(Game.newGame.copy(stage = 4), keys)
    assertEquals(stage4.head, Picture("/backgrounds/barcelona.png", 0, 0, Board.Width, Board.Height, List(Backgrounds.Sky)))
  }
}
