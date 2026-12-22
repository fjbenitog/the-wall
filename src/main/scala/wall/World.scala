package wall

import cats.data.State

import scala.swing.event.Key

/** Everything that can happen to the program (Elm's Msg). The runtime turns Swing events and clock ticks into these. */
sealed trait Event
object Event {
  case object Tick                         extends Event
  final case class KeyDown(key: Key.Value) extends Event
  final case class KeyUp(key: Key.Value)   extends Event

  /** Answer to Effect.RandomLaunchAngle: the runtime made the random number, the logic uses it. */
  final case class Launch(angle: Double) extends Event
}

/** Side effects the logic asks for (Elm's Cmd). Only described here; the runtime performs them. */
sealed trait Effect
object Effect {
  final case class Play(sfx: Sfx)              extends Effect
  final case class SaveKeys(keys: KeyBindings) extends Effect

  /** Asks the runtime for a random angle, which comes back as Event.Launch. Keeps update deterministic. */
  case object RandomLaunchAngle extends Effect
}

/**
 * Which screen the program shows: one of the menus, or a game. What's going on inside a game (serving,
 * paused, game over...) is the game's own Phase.
 */
sealed trait Screen
object Screen {
  case object Title extends Screen

  /** Key redefinition. `left` is set once the first key has been chosen; `error` explains a refused key. */
  final case class RedefineKeys(left: Option[Key.Value], error: Option[String]) extends Screen

  case object InGame extends Screen
}

/**
 * The whole program state (Elm's Model): the screen shown, the game (on the menus, a fresh one shown behind
 * them), the chosen keys, the keys held down right now, whether the background music is on, and whether the
 * hidden power-ups are shown (a back door for testing).
 */
final case class World(
    screen: Screen,
    game: Game,
    bindings: KeyBindings,
    held: Set[Key.Value],
    musicOn: Boolean,
    showBonuses: Boolean = false
) {
  def input: GameLogic.Input = GameLogic.Input(held(bindings.left), held(bindings.right))

  def inGame: Boolean = screen == Screen.InGame
}

/**
 * The pure update function: each Event is a State step on the World that yields the effects to perform.
 * All rules of the program live here and below.
 */
object World {

  def init(bindings: KeyBindings): World = World(Screen.Title, Game.newGame, bindings, Set.empty, musicOn = true)

  def update(event: Event): State[World, List[Effect]] = State(handle(_, event))

  private def handle(world: World, event: Event): (World, List[Effect]) = event match {
    case Event.Tick if world.inGame => withGame(world)(GameLogic.step(world.game, world.input))
    case Event.Tick                 => (world, Nil)
    case Event.KeyDown(key)         => keyDown(world.copy(held = world.held + key), key, repeated = world.held(key))
    case Event.KeyUp(key)           => (world.copy(held = world.held - key), Nil)
    case Event.Launch(angle)        => launch(world, angle)
  }

  /** Puts a GameLogic result back in the world, turning its sounds into Play effects. */
  private def withGame(world: World)(result: (Game, List[Sfx])): (World, List[Effect]) = {
    val (game, sounds) = result
    (world.copy(game = game), sounds.map(Effect.Play))
  }

  private def launch(world: World, angle: Double): (World, List[Effect]) =
    if (world.inGame && world.game.phase == Phase.Serve) withGame(world)(GameLogic.launch(world.game, angle))
    else (world, Nil)

  /** `repeated` is true when the key was already held: the keyboard's auto-repeat, not a new press. */
  private def keyDown(world: World, key: Key.Value, repeated: Boolean): (World, List[Effect]) = world.screen match {
    case Screen.Title                 => onTitle(world, key)
    case Screen.RedefineKeys(left, _) => redefine(world, left, key)
    case Screen.InGame                => inGame(world, key, repeated)
  }

  private def onTitle(world: World, key: Key.Value): (World, List[Effect]) = key match {
    case Key.Space => startGame(world)
    case Key.K     => redefining(world, None, None)
    case Key.M     => toggleMusic(world)
    case _         => (world, Nil)
  }

  /** Movement keys only change `held` (read on the next tick); every other key is a command. */
  private def inGame(world: World, key: Key.Value, repeated: Boolean): (World, List[Effect]) = world.game.phase match {
    case phase if !repeated && skipsStage(world, phase)     => show(world, Game.nextStage(world.game))
    case phase if !repeated && revealsBonuses(world, phase) => (world.copy(showBonuses = !world.showBonuses), Nil)
    case _ if isMovement(world, key)                        => (world, Nil)
    case phase                                              => command(world, phase, key)
  }

  /**
   * Back door for testing: holding Ctrl + W + L + T together during a game jumps to the next stage. Only a
   * fresh press completes it, so auto-repeat while holding the keys doesn't skip stage after stage.
   */
  private val SkipStageKeys: Set[Key.Value] = Set(Key.Control, Key.W, Key.L, Key.T)

  private def skipsStage(world: World, phase: Phase): Boolean = phase != Phase.GameOver && SkipStageKeys.subsetOf(world.held)

  /**
   * Back door for testing: holding Ctrl + W + L + D together during a game shows which bricks hide a
   * power-up, and which one; doing it again hides them. Only a fresh press toggles, like the stage skip.
   */
  private val RevealBonusKeys: Set[Key.Value] = Set(Key.Control, Key.W, Key.L, Key.D)

  private def revealsBonuses(world: World, phase: Phase): Boolean = phase != Phase.GameOver && RevealBonusKeys.subsetOf(world.held)

  private def isMovement(world: World, key: Key.Value): Boolean =
    key == world.bindings.left || key == world.bindings.right

  private def command(world: World, phase: Phase, key: Key.Value): (World, List[Effect]) = (phase, key) match {
    case (Phase.GameOver, Key.Space)     => startGame(world)
    case (Phase.StageCleared, Key.Space) => show(world, Game.nextStage(world.game))
    case (Phase.Serve, Key.Space)        => (world, List(Effect.RandomLaunchAngle))
    case (Phase.Playing, Key.Space)      => withGame(world)(GameLogic.action(world.game))
    case (Phase.Playing, Key.P)          => show(world, world.game.copy(phase = Phase.Paused))
    case (Phase.Paused, Key.P)           => show(world, world.game.copy(phase = Phase.Playing))
    case (_, Key.M)                      => toggleMusic(world)
    case (_, Key.Escape)                 => toTitle(world)
    case _                               => (world, Nil)
  }

  /** First key pressed becomes LEFT, second becomes RIGHT. ESC cancels and keeps the old keys. */
  private def redefine(world: World, left: Option[Key.Value], key: Key.Value): (World, List[Effect]) = (left, key) match {
    case (_, Key.Escape)                            => (world.copy(screen = Screen.Title), Nil)
    case (_, k) if KeyBindings.Reserved.contains(k) => redefining(world, left, Some(s"$k is reserved, choose another key"))
    case (None, k)                                  => redefining(world, Some(k), None)
    case (Some(l), k) if k == l                     => redefining(world, left, Some("RIGHT must be different from LEFT"))
    case (Some(l), k) =>
      val bindings = KeyBindings(l, k)
      (world.copy(screen = Screen.Title, bindings = bindings), List(Effect.SaveKeys(bindings)))
  }

  private def redefining(world: World, left: Option[Key.Value], error: Option[String]): (World, List[Effect]) =
    (world.copy(screen = Screen.RedefineKeys(left, error)), Nil)

  private def startGame(world: World): (World, List[Effect]) = (world.copy(screen = Screen.InGame, game = Game.newGame), Nil)

  /** The game is dropped; a fresh one waits behind the menu. */
  private def toTitle(world: World): (World, List[Effect]) = (world.copy(screen = Screen.Title, game = Game.newGame), Nil)

  private def toggleMusic(world: World): (World, List[Effect]) = (world.copy(musicOn = !world.musicOn), Nil)

  private def show(world: World, game: Game): (World, List[Effect]) = (world.copy(game = game), Nil)

  /**
   * What should be heard right now, like `view` but for sound: the runtime makes the speakers match it.
   * Each stage has its song (Songs.forStage); it plays while serving, playing or losing a life (so pausing silences it)
   * and speeds up with the ball, from the song's base tempo up to its max tempo.
   */
  def music(world: World): Music = world.game.phase match {
    case Phase.Serve | Phase.Playing | Phase.LifeLost(_) if world.inGame && world.musicOn => songFor(world.game)
    case _                                                                                => Music.Silent
  }

  private def songFor(game: Game): Music.Playing = {
    val index = Songs.forStage(game.stage)
    Music.Playing(index, tempo(Songs.all(index), game.balls))
  }

  /** Base tempo while the balls are slow (or resting on the paddle), up to the max tempo when one is at top speed. */
  private def tempo(song: Song, balls: List[Ball]): Int = {
    val fastest = balls.map(_.speed).maxOption.getOrElse(0.0)
    val speedUp = math.max(0.0, fastest - Ball.StartSpeed) / (Ball.MaxSpeed - Ball.StartSpeed)
    song.baseTempo + math.round(speedUp * (song.maxTempo - song.baseTempo)).toInt
  }
}
