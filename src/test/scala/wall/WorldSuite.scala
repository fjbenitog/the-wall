package wall

import cats.syntax.all._

import scala.swing.event.Key

import wall.Event._

class WorldSuite extends munit.FunSuite {

  private val title = World.init(KeyBindings.Default)

  /** Runs events one after another, like the runtime does, keeping every effect. */
  private def run(world: World, events: Event*): (World, List[Effect]) =
    events.toList.flatTraverse(World.update).run(world).value

  /** A key pressed and released, like a real keyboard sends it. */
  private def tap(key: Key.Value): List[Event] = List(KeyDown(key), KeyUp(key))

  private def phase(world: World, events: Event*): Phase = run(world, events: _*)._1.game.phase

  private def screen(world: World, events: Event*): Screen = run(world, events: _*)._1.screen

  /** A world in the middle of this game. */
  private def playingWith(game: Game): World = title.copy(screen = Screen.InGame, game = game)

  test("SPACE on the title starts a new game, waiting to serve") {
    assertEquals(phase(title, KeyDown(Key.Space)), Phase.Serve)
  }

  test("SPACE when serving asks the runtime for a random angle and doesn't launch yet") {
    val (world, effects) = run(title, KeyDown(Key.Space), KeyDown(Key.Space))
    assertEquals(world.game.phase, Phase.Serve)
    assertEquals(effects, List(Effect.RandomLaunchAngle))
  }

  test("the random angle coming back launches the ball") {
    val (world, effects) = run(title, KeyDown(Key.Space), Launch(0))
    assertEquals(world.game.phase, Phase.Playing)
    assertEquals(effects, List(Effect.Play(Sfx.Launch)))
  }

  test("a late launch angle is ignored if we're no longer serving") {
    assertEquals(run(title, Launch(0))._1, title)
  }

  test("the game behind the menu stays still: ticks and movement keys do nothing there") {
    assertEquals(run(title, KeyDown(Key.Right), Tick, Tick)._1.game, title.game)
  }

  test("P pauses and resumes") {
    val playing = run(title, KeyDown(Key.Space), Launch(0))._1
    assertEquals(phase(playing, KeyDown(Key.P)), Phase.Paused)
    assertEquals(phase(playing, KeyDown(Key.P), KeyDown(Key.P)), Phase.Playing)
  }

  test("ESC goes back to the title from anywhere") {
    assertEquals(screen(title, KeyDown(Key.Space), Launch(0), KeyDown(Key.Escape)), Screen.Title)
  }

  test("holding the right key moves the paddle on each tick, releasing it stops") {
    val serving = run(title, KeyDown(Key.Space))._1
    val held    = run(serving, KeyDown(Key.Right), Tick, Tick)._1
    val stopped = run(held, KeyUp(Key.Right), Tick)._1
    assertEquals(held.game.paddle.x, serving.game.paddle.x + Paddle.Speed + (Paddle.Speed + Paddle.Acceleration)) // speeding up
    assertEquals(stopped.game.paddle.x, held.game.paddle.x)
  }

  test("tick sounds come out as Play effects") {
    val playing = playingWith(Game.newGame.copy(phase = Phase.Playing, balls = List(Ball(3, 400, -3, -2, 3, 400)))) // below the wall
    assertEquals(World.update(Tick).runA(playing).value, List(Effect.Play(Sfx.WallHit)))
  }

  test("redefining keys: LEFT then RIGHT, saved and used for moving") {
    val (world, effects) = run(title, tap(Key.K) ++ tap(Key.A) ++ tap(Key.D): _*)
    assertEquals(world.bindings, KeyBindings(Key.A, Key.D))
    assertEquals(world.screen, Screen.Title)
    assertEquals(effects, List(Effect.SaveKeys(KeyBindings(Key.A, Key.D))))

    val serving = run(world, tap(Key.Space): _*)._1
    val moved   = run(serving, KeyDown(Key.D), Tick)._1
    assertEquals(moved.game.paddle.x, serving.game.paddle.x + Paddle.Speed)
  }

  test("redefining keys: reserved and repeated keys show an error") {
    assertEquals(
      screen(title, KeyDown(Key.K), KeyDown(Key.Space)),
      Screen.RedefineKeys(None, Some("Space is reserved, choose another key"))
    )
    assertEquals(
      screen(title, KeyDown(Key.K), KeyDown(Key.A), KeyDown(Key.A)),
      Screen.RedefineKeys(Some(Key.A), Some("RIGHT must be different from LEFT"))
    )
  }

  test("redefining keys: ESC cancels and keeps the old keys") {
    val (world, effects) = run(title, KeyDown(Key.K), KeyDown(Key.A), KeyDown(Key.Escape))
    assertEquals(world.bindings, KeyBindings.Default)
    assertEquals(world.screen, Screen.Title)
    assertEquals(effects, Nil)
  }

  test("music: silent on the title, the theme at base tempo when serving") {
    assertEquals(World.music(title), Music.Silent)
    assertEquals(World.music(run(title, KeyDown(Key.Space))._1), Music.Playing(0, Songs.all(0).baseTempo))
  }

  test("music: silent while paused, back when resuming") {
    val playing = run(title, KeyDown(Key.Space), Launch(0))._1
    assertEquals(World.music(run(playing, KeyDown(Key.P))._1), Music.Silent)
    assertEquals(World.music(run(playing, KeyDown(Key.P), KeyDown(Key.P))._1), Music.Playing(0, Songs.all(0).baseTempo))
  }

  test("music: M turns it off and on again") {
    val serving = run(title, KeyDown(Key.Space))._1
    val muted   = run(serving, KeyDown(Key.M))._1
    assertEquals(World.music(muted), Music.Silent)
    assertEquals(World.music(run(muted, KeyDown(Key.M))._1), Music.Playing(0, Songs.all(0).baseTempo))
  }

  test("music: faster ball, faster theme, up to the max tempo") {
    val playing = run(title, KeyDown(Key.Space), Launch(0))._1
    val fast    = playing.copy(game = playing.game.copy(balls = playing.game.balls.map(_.withDirection(0, Ball.MaxSpeed))))
    assertEquals(World.music(fast), Music.Playing(0, Songs.all(0).maxTempo))
  }

  test("M can't be used as a movement key") {
    assertEquals(
      screen(title, KeyDown(Key.K), KeyDown(Key.M)),
      Screen.RedefineKeys(None, Some("M is reserved, choose another key"))
    )
  }

  test("SPACE after clearing a stage starts the next one, keeping score and lives") {
    val cleared = playingWith(Game.newGame.copy(phase = Phase.StageCleared, score = 1234, lives = 1))
    val next    = run(cleared, KeyDown(Key.Space))._1.game
    assertEquals(next.stage, 2)
    assertEquals(next.phase, Phase.Serve)
    assertEquals((next.score, next.lives), (1234, 1))
    assertEquals(next.bricks, Stage.withBonuses(2, Stage.layout(2)))
    assertEquals(next.balls, List(Ball.onPaddle(Paddle.centered)))
  }

  test("a new game always starts at stage 1") {
    val over = playingWith(Game.newGame.copy(phase = Phase.GameOver, stage = 7))
    assertEquals(run(over, KeyDown(Key.Space))._1.game.stage, 1)
  }

  private val skipCombo: List[Event] = List(KeyDown(Key.Control), KeyDown(Key.W), KeyDown(Key.L), KeyDown(Key.T))

  test("back door: holding Ctrl + W + L + T during a game jumps to the next stage, keeping the score") {
    val playing = run(title, KeyDown(Key.Space), Launch(0))._1
    val scored  = playing.copy(game = playing.game.copy(score = 500))
    val skipped = run(scored, skipCombo: _*)._1.game
    assertEquals(skipped.stage, 2)
    assertEquals(skipped.phase, Phase.Serve)
    assertEquals(skipped.score, 500)
  }

  test("back door: the order of the four keys doesn't matter") {
    val serving = run(title, KeyDown(Key.Space))._1
    assertEquals(run(serving, KeyDown(Key.T), KeyDown(Key.L), KeyDown(Key.W), KeyDown(Key.Control))._1.game.stage, 2)
  }

  test("back door: auto-repeat skips once; releasing and pressing a key again skips another stage") {
    val serving  = run(title, KeyDown(Key.Space))._1
    val repeated = run(serving, skipCombo ++ List(KeyDown(Key.T), KeyDown(Key.T)): _*)._1
    assertEquals(repeated.game.stage, 2)
    assertEquals(run(repeated, KeyUp(Key.T), KeyDown(Key.T))._1.game.stage, 3)
  }

  private val revealCombo: List[Event] = List(KeyDown(Key.Control), KeyDown(Key.W), KeyDown(Key.L), KeyDown(Key.D))
  private val inGame: World         = run(title, KeyDown(Key.Space))._1 // serving stage 1

  test("back door: Ctrl + W + L + D shows the hidden power-ups; pressing it again hides them") {
    val shown = run(inGame, revealCombo: _*)._1
    assert(shown.showBonuses)
    assertEquals(shown.game, inGame.game)
    val hidden = run(shown, KeyUp(Key.D), KeyDown(Key.D))._1
    assert(!hidden.showBonuses)
  }

  test("back door: holding Ctrl + W + L + D (auto-repeat) doesn't flicker") {
    assert(run(inGame, revealCombo ++ List(KeyDown(Key.D), KeyDown(Key.D)): _*)._1.showBonuses)
  }

  test("back door: showing power-ups does nothing on the title screen") {
    assert(!run(title, revealCombo: _*)._1.showBonuses)
  }

  test("back door: does nothing on the title screen") {
    assertEquals(run(title, skipCombo: _*)._1, title.copy(held = skipCombo.collect { case KeyDown(key) => key }.toSet))
  }

  test("music: each stage plays its own song, cycling through all of them") {
    def songAt(stage: Int): Music =
      World.music(playingWith(Game.newGame.copy(stage = stage)))
    val songs = (1 to Songs.all.size).map(songAt)
    assertEquals(songs.collect { case Music.Playing(song, _) => song }, (0 until Songs.all.size).toVector)
    assertEquals(songAt(Songs.all.size + 1), songAt(1))
    assertEquals(songAt(3), Music.Playing(2, Songs.all(2).baseTempo))
  }
}
