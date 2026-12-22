package wall

import cats.data.State
import cats.syntax.all._

/**
 * The game's rules, frame by frame. This file is the overview: what a frame does and in which order. The
 * details live in BallRules (moving and bouncing one ball) and PowerUps (capsules, multi-ball, laser).
 *
 * Every rule is a plain function `Game => (Game, List[Sfx])`: the next game and the sounds it makes.
 * `inOrder` runs a list of rules one after another, each on the game the previous one left.
 */
object GameLogic {

  final case class Input(left: Boolean, right: Boolean) {
    def direction: Int = (if (right) 1 else 0) - (if (left) 1 else 0)
  }

  private type Rule = Game => (Game, List[Sfx])

  /** Max distance (px) a ball moves between collision checks, so a fast ball can't jump over a brick. */
  private val MaxSubStep: Double = 4

  // ---- What the World asks for ----

  /** One frame (1/60 s). */
  def step(game: Game, input: Input): (Game, List[Sfx]) = game.phase match {
    case Phase.Serve           => (followPaddle(game, input.direction), Nil)
    case Phase.Playing         => playingFrame(input.direction)(game)
    case Phase.LifeLost(frame) => lifeLostFrame(game, frame)
    case _                     => (game, Nil)
  }

  /** The angle is passed in (not random here) so the logic stays deterministic and testable. */
  def launch(game: Game, angle: Double): (Game, List[Sfx]) =
    (game.copy(phase = Phase.Playing, balls = game.balls.map(_.withDirection(angle, Ball.StartSpeed))), List(Sfx.Launch))

  /** SPACE while playing: releases the balls stuck to a sticky paddle, or fires the laser. */
  def action(game: Game): (Game, List[Sfx]) =
    if (game.phase == Phase.Playing) PowerUps.action(game) else (game, Nil)

  // ---- Running rules in order ----

  /**
   * Runs the rules one after another, each on the game the previous one left, joining their sounds. Once the
   * game stops being played (the last ball lost, the wall cleared) the remaining rules are skipped.
   * State does the passing along: `flatTraverse` runs each rule as a State step and joins the sound lists.
   */
  private def inOrder(rules: List[Rule]): Rule =
    game => rules.flatTraverse(whilePlaying).run(game).value

  private def whilePlaying(rule: Rule): State[Game, List[Sfx]] =
    State(game => if (game.phase == Phase.Playing) rule(game) else (game, Nil))

  // ---- One frame while playing ----

  private def playingFrame(direction: Int): Rule =
    inOrder(List(movePaddle(direction), moveBalls, PowerUps.moveCapsules, PowerUps.moveBullets, clearWall))

  /** Waiting to serve: the ball sits on the middle of the paddle and goes where it goes. */
  private def followPaddle(game: Game, direction: Int): Game = {
    val paddle = game.paddle.move(direction)
    game.copy(paddle = paddle, balls = List(Ball.onPaddle(paddle)))
  }

  /** Balls stuck to a sticky paddle move with it. */
  private def movePaddle(direction: Int)(game: Game): (Game, List[Sfx]) = {
    val paddle = game.paddle.move(direction)
    (game.copy(paddle = paddle, balls = game.balls.map(BallRules.carried(paddle))), Nil)
  }

  /** In as many sub-steps as the fastest ball needs, so no ball moves more than MaxSubStep between checks. */
  private def moveBalls(game: Game): (Game, List[Sfx]) = {
    val count = subStepCount(game)
    inOrder(List.fill(count)(subStep(1.0 / count)))(game)
  }

  private def subStepCount(game: Game): Int = {
    val fastest = game.balls.filterNot(_.isStuck).map(_.speed).maxOption.getOrElse(0.0)
    math.max(1, math.ceil(fastest / MaxSubStep).toInt)
  }

  /** Every ball moves a bit, then lost balls and a cleared wall are checked. */
  private def subStep(fraction: Double): Rule =
    inOrder(List(moveEachBall(fraction), dropFallenBalls, clearWall))

  /** One ball after another, so a brick broken by one ball is already gone for the next. */
  private def moveEachBall(fraction: Double)(game: Game): (Game, List[Sfx]) = {
    val (after, moved)  = game.balls.traverse(ball => State(BallRules.move(fraction, ball))).run(game).value
    val (balls, sounds) = moved.unzip
    (after.copy(balls = balls), sounds.flatten)
  }

  private def clearWall(game: Game): (Game, List[Sfx]) =
    if (game.cleared && game.phase == Phase.Playing) (game.copy(phase = Phase.StageCleared), List(Sfx.Win))
    else (game, Nil)

  // ---- Losing a life ----

  /** Balls that fell out of the bottom are gone. Losing the last one costs a life. */
  private def dropFallenBalls(game: Game): (Game, List[Sfx]) = {
    val inPlay = game.balls.filter(_.y - Ball.Radius <= Board.Height)
    if (inPlay.nonEmpty) (game.copy(balls = inPlay), Nil)
    else (lifeLost(game), List(Sfx.LifeLost))
  }

  /** The paddle stays where it was, to explode there; the balls, power-up and anything falling or flying go. */
  private def lifeLost(game: Game): Game =
    game.copy(phase = Phase.LifeLost(0), lives = math.max(0, game.lives - 1), balls = Nil, power = None, capsules = Nil, bullets = Nil)

  /**
   * The animation plays out (the Renderer draws it from the frame number). Then the spare paddle is in place
   * and the game serves again, or, if that was the last life, it's game over.
   */
  private def lifeLostFrame(game: Game, frame: Int): (Game, List[Sfx]) =
    if (frame + 1 < lifeLostFrames(game)) (game.copy(phase = Phase.LifeLost(frame + 1)), Nil)
    else if (game.lives > 0) (game.serving, List(Sfx.Respawn))
    else (game.copy(phase = Phase.GameOver), List(Sfx.GameOver))

  /** With no spare left there's nothing to fly in: just the explosion. */
  private def lifeLostFrames(game: Game): Int = if (game.lives > 0) Phase.LifeLost.Frames else Phase.LifeLost.ExplosionFrames
}
