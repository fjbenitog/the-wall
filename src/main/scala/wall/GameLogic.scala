package wall

import cats.data.State
import cats.syntax.all._

/**
 * Pure game rules: given the current game and the input, compute the next frame and the sounds to play.
 *
 * Every piece of logic is a `Step`: a State that reads/updates the Game and returns the sounds it wants
 * played. Steps are combined with flatMap / flatSequence, which pass the updated Game from one to the next
 * and join the sound lists.
 *
 * The rules for one ball are `BallStep`s: the same idea over a `Turn`, the game plus the ball being moved.
 * Each frame the game passes from ball to ball, so a brick broken by one ball is already gone for the next.
 */
object GameLogic {

  final case class Input(left: Boolean, right: Boolean) {
    def direction: Int = (if (right) 1 else 0) - (if (left) 1 else 0)
  }

  private type Step = State[Game, List[Sfx]]

  /** The game while one ball moves: the rules for that ball read and change both. */
  private final case class Turn(game: Game, ball: Ball)
  private type BallStep = State[Turn, List[Sfx]]

  /** Max distance (px) a ball moves between collision checks, so a fast ball can't jump over a brick. */
  private val MaxSubStep: Double     = 4
  private val MaxBounceAngle: Double = math.toRadians(60)
  private val MinSteepness: Double   = 0.3

  /** After this many bounces off walls and steel without touching the paddle or a breakable brick, nudge. */
  private val MaxIdleBounces: Int = 10
  private val NudgeAngle: Double  = math.toRadians(12)

  /** Multi-ball: each ball becomes five, fanned out around its direction. Never more than MaxBalls. */
  private val SplitAngles: List[Double] = List(-30, -15, 0, 15, 30).map(math.toRadians(_))
  private val MaxBalls: Int             = 15

  /** Laser bullets leave from the cannons, this far in from each end of the paddle. */
  private val CannonInset: Double = 10

  // ---- Public API: runs the State, so callers just see plain functions ----

  def step(game: Game, input: Input): (Game, List[Sfx]) = frame(input).run(game).value

  /** The angle is passed in (not random here) so the logic stays deterministic and testable. */
  def launch(game: Game, angle: Double): (Game, List[Sfx]) = launchBall(angle).run(game).value

  /** SPACE while playing: releases the balls stuck to a sticky paddle, or fires the laser. */
  def action(game: Game): (Game, List[Sfx]) =
    if (game.phase != Phase.Playing) (game, Nil)
    else if (game.balls.exists(_.isStuck)) (game.copy(balls = game.balls.map(released(game.paddle))), List(Sfx.Launch))
    else if (game.power.contains(PowerUp.Laser) && game.bullets.isEmpty) (game.copy(bullets = shots(game.paddle)), List(Sfx.Laser))
    else (game, Nil)

  // ---- Building blocks ----

  private val silent: Step = State.pure(Nil)

  /** A step that only changes the game and plays no sound. */
  private def update(change: Game => Game): Step = State.modify(change).as(List.empty[Sfx])

  /** A ball step that only changes the ball and plays no sound. */
  private def updateBall(change: Ball => Ball): BallStep = State.modify[Turn](turn => turn.copy(ball = change(turn.ball))).as(Nil)

  private val isPlaying: State[Game, Boolean] = State.inspect(_.phase == Phase.Playing)

  /** Runs `step` only while the game is still being played (a sub-step may have lost the last ball or won). */
  private def whenPlaying(step: Step): Step = isPlaying.ifM(step, silent)

  // ---- One frame ----

  private def frame(input: Input): Step = State.inspect[Game, Phase](_.phase).flatMap(frameFor(input))

  private def frameFor(input: Input)(phase: Phase): Step = phase match {
    case Phase.Serve   => followPaddle(input.direction)
    case Phase.Playing => playingFrame(input.direction)
    case Phase.LifeLost(frame) => lifeLostFrame(frame)
    case _             => silent
  }

  private def playingFrame(direction: Int): Step =
    List(movePaddle(direction), carryStuckBalls, play, whenPlaying(moveCapsules), whenPlaying(moveBullets), whenPlaying(clearWall)).flatSequence

  private def launchBall(angle: Double): Step =
    State(game => (game.copy(phase = Phase.Playing, balls = game.balls.map(_.withDirection(angle, Ball.StartSpeed))), List(Sfx.Launch)))

  private def followPaddle(direction: Int): Step = update(paddleWithBall(direction))

  private def paddleWithBall(direction: Int)(game: Game): Game = {
    val paddle = game.paddle.move(direction)
    game.copy(paddle = paddle, balls = List(Ball.onPaddle(paddle)))
  }

  private def movePaddle(direction: Int): Step = update(game => game.copy(paddle = game.paddle.move(direction)))

  /** Balls stuck to a sticky paddle move with it. */
  private val carryStuckBalls: Step = update(game => game.copy(balls = game.balls.map(carried(game.paddle))))

  private def carried(paddle: Paddle)(ball: Ball): Ball =
    ball.stuck.fold(ball)(offset => ball.copy(x = paddle.x + offset, prevX = paddle.x + offset))

  private def play: Step = State.inspect(subStepCount).flatMap(subSteps)

  /** Enough sub-steps for the fastest ball. */
  private def subStepCount(game: Game): Int = {
    val fastest = game.balls.filterNot(_.isStuck).map(_.speed).maxOption.getOrElse(0.0)
    math.max(1, math.ceil(fastest / MaxSubStep).toInt)
  }

  private def subSteps(count: Int): Step = List.fill(count)(whenPlaying(subStep(1.0 / count))).flatSequence

  /** Move every ball a bit (applying its rules), then check for lost balls and a cleared wall. */
  private def subStep(fraction: Double): Step = List(moveBalls(fraction), dropFallenBalls, clearWall).flatSequence

  private def moveBalls(fraction: Double): Step =
    State.inspect[Game, List[Ball]](_.balls).flatMap(_.traverse(moveBall(fraction))).flatMap(storeBalls)

  /** One ball's sub-step: it moves, then its rules apply in order. A stuck ball waits for SPACE. */
  private def moveBall(fraction: Double)(ball: Ball): State[Game, (Ball, List[Sfx])] = State { game =>
    if (ball.isStuck) (game, (ball, Nil))
    else {
      val (turn, sounds) = ballRules(fraction).run(Turn(game, ball)).value
      (turn.game, (turn.ball, sounds))
    }
  }

  private def storeBalls(moved: List[(Ball, List[Sfx])]): Step =
    State(game => (game.copy(balls = moved.map(_._1)), moved.flatMap(_._2)))

  private def ballRules(fraction: Double): BallStep =
    (updateBall(_.advance(fraction)) :: List(bounceOffWalls, bounceOffPaddle, hitBrick, unstick)).flatSequence

  // ---- Rules for one ball ----

  private val bounceOffWalls: BallStep = State { turn =>
    val ball = turn.ball
    val r    = Ball.Radius
    val bounced =
      if (ball.x - r < 0) Some(ball.copy(x = r, vx = math.abs(ball.vx)))
      else if (ball.x + r > Board.Width) Some(ball.copy(x = Board.Width - r, vx = -math.abs(ball.vx)))
      else if (ball.y - r < Board.HudHeight) Some(ball.copy(y = Board.HudHeight + r, vy = math.abs(ball.vy)))
      else None
    bounced.fold((turn, List.empty[Sfx]))(b => (turn.copy(ball = idle(b)), List(Sfx.WallHit)))
  }

  /** The further from the centre the ball hits the paddle, the wider the bounce angle. A sticky paddle holds it. */
  private val bounceOffPaddle: BallStep = State { turn =>
    val ball   = turn.ball
    val paddle = turn.game.paddle
    val r      = Ball.Radius
    val hits =
      ball.vy > 0 &&
        ball.y + r >= Paddle.Y && ball.y - r <= Paddle.Y + Paddle.Height &&
        ball.x >= paddle.x - r && ball.x <= paddle.x + paddle.width + r
    if (!hits) (turn, Nil)
    else if (turn.game.power.contains(PowerUp.Sticky)) (turn.copy(ball = stuckOn(paddle, ball)), List(Sfx.PaddleHit))
    else {
      val bounced = ball.copy(y = Paddle.Y - r, idleBounces = 0).withDirection(bounceAngle(paddle, ball.x), ball.speed)
      (turn.copy(ball = bounced), List(Sfx.PaddleHit))
    }
  }

  private def bounceAngle(paddle: Paddle, x: Double): Double =
    math.max(-1.0, math.min(1.0, (x - paddle.centerX) / (paddle.width / 2))) * MaxBounceAngle

  /** Resting on the paddle where it landed, keeping its speed for when it's released. */
  private def stuckOn(paddle: Paddle, ball: Ball): Ball = {
    val offset = math.max(0.0, math.min(paddle.width, ball.x - paddle.x))
    Ball.at(paddle.x + offset).copy(vx = ball.vx, vy = ball.vy, stuck = Some(offset))
  }

  /** Leaves at the angle it would have bounced from where it sits, and never slower than a new ball. */
  private def released(paddle: Paddle)(ball: Ball): Ball =
    if (!ball.isStuck) ball
    else ball.copy(stuck = None).withDirection(bounceAngle(paddle, ball.x), math.max(ball.speed, Ball.StartSpeed))

  private val hitBrick: BallStep = State { turn =>
    firstHit(turn.game.bricks, turn.ball) match {
      case Some((index, bounced)) => hitBrickAt(turn.game, index, bounced)
      case None                   => (turn, Nil)
    }
  }

  /** The first brick the ball touches while moving into it: its index, and the ball bounced off it. */
  private def firstHit(bricks: Vector[Brick], ball: Ball): Option[(Int, Ball)] =
    bricks.iterator.zipWithIndex
      .flatMap { case (brick, index) => bounceOff(brick, ball).map((index, _)) }
      .nextOption()

  /** Steel only bounces the ball (an idle bounce); a breakable brick also speeds it up. */
  private def hitBrickAt(game: Game, index: Int, bounced: Ball): (Turn, List[Sfx]) = {
    val ball          = if (game.bricks(index).isUnbreakable) idle(bounced) else bounced.spedUp.copy(idleBounces = 0)
    val (after, hit) = damage(game, index)
    (Turn(after, ball), List(hit))
  }

  /**
   * None if the ball doesn't touch the brick, or only grazes it while already moving away (no hit then: a
   * graze over several sub-steps must not count as several hits).
   *
   * Otherwise the ball goes back to where it was before this step (free space) and its speed is reflected off
   * the brick. The normal goes from the brick's closest point to where the ball came from: straight out of a
   * side for a side hit, diagonal for a corner hit.
   *
   * Simpler rules failed with bricks that don't break: flipping one axis let the ball drill through an inside
   * corner; choosing the axis by overlap, or taking the normal at the new position, froze the ball on corners
   * it was sliding past (put back every step, never reflected).
   */
  private def bounceOff(brick: Brick, ball: Ball): Option[Ball] =
    if (!brick.touches(ball)) None
    else {
      val (nx, ny) = normal(brick, ball.prevX, ball.prevY)
      val towards  = ball.vx * nx + ball.vy * ny
      if (towards >= 0) None
      else Some(steepEnough(ball.copy(x = ball.prevX, y = ball.prevY, vx = ball.vx - 2 * towards * nx, vy = ball.vy - 2 * towards * ny)))
    }

  /** Unit vector from the closest point of the brick to the point (x, y). */
  private def normal(brick: Brick, x: Double, y: Double): (Double, Double) = {
    val dx     = x - math.max(brick.x, math.min(x, brick.x + Brick.Width))
    val dy     = y - math.max(brick.y, math.min(y, brick.y + Brick.Height))
    val length = math.hypot(dx, dy)
    if (length > 0) (dx / length, dy / length) else nearestSide(brick, x, y)
  }

  /** The point is inside the brick (the ball started a step overlapping it): out through the nearest side. */
  private def nearestSide(brick: Brick, x: Double, y: Double): (Double, Double) =
    List(
      (x - brick.x, (-1.0, 0.0)),
      (brick.x + Brick.Width - x, (1.0, 0.0)),
      (y - brick.y, (0.0, -1.0)),
      (brick.y + Brick.Height - y, (0.0, 1.0))
    ).minBy(_._1)._2

  /**
   * Keeps at least MinSteepness of the speed vertical. A corner bounce can send the ball almost flat, and a
   * flat ball would bounce between the side walls for ever without reaching a brick or the paddle.
   */
  private def steepEnough(ball: Ball): Ball = {
    val speed = ball.speed
    if (math.abs(ball.vy) >= speed * MinSteepness) ball
    else {
      val vy = (if (ball.vy < 0) -1 else 1) * speed * MinSteepness
      val vx = (if (ball.vx < 0) -1 else 1) * math.sqrt(speed * speed - vy * vy)
      ball.copy(vx = vx, vy = vy)
    }
  }

  private def idle(ball: Ball): Ball = ball.copy(idleBounces = ball.idleBounces + 1)

  /**
   * Steel bricks and walls can form a pocket where a ball repeats the same path for ever, never reaching
   * the paddle or a brick it can break: no input from the player can get it out. After MaxIdleBounces such
   * bounces the ball's direction is turned by NudgeAngle, which puts it on a different path.
   */
  private val unstick: BallStep = updateBall { ball =>
    if (ball.idleBounces < MaxIdleBounces) ball
    else steepEnough(rotated(ball, NudgeAngle)).copy(idleBounces = 0)
  }

  private def rotated(ball: Ball, angle: Double): Ball = {
    val (cos, sin) = (math.cos(angle), math.sin(angle))
    ball.copy(vx = ball.vx * cos - ball.vy * sin, vy = ball.vx * sin + ball.vy * cos)
  }

  // ---- Bricks: the same damage from a ball or a bullet ----

  /** What one hit does to the brick at `index`, and the sound of it. A broken brick drops its power-up. */
  private def damage(game: Game, index: Int): (Game, Sfx) = {
    val brick = game.bricks(index)
    brick.hit match {
      case None =>
        val broken = game.copy(
          bricks = game.bricks.patch(index, Nil, 1),
          score = game.score + brick.points,
          capsules = game.capsules ++ brick.bonus.map(Capsule(_, brick.centerX, brick.centerY))
        )
        (broken, Sfx.BrickHit)
      case Some(same) if same.isUnbreakable => (game, Sfx.Clank)
      case Some(damaged)                    => (game.copy(bricks = game.bricks.updated(index, damaged)), Sfx.Crack)
    }
  }

  // ---- Lost balls, capsules, bullets, a cleared wall ----

  /** Balls that fell out of the bottom are gone. Losing the last one costs a life. */
  private val dropFallenBalls: Step = State { game =>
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
  private def lifeLostFrame(frame: Int): Step = State { game =>
    if (frame + 1 < lifeLostFrames(game)) (game.copy(phase = Phase.LifeLost(frame + 1)), Nil)
    else if (game.lives > 0) (game.serving, List(Sfx.Respawn))
    else (game.copy(phase = Phase.GameOver), List(Sfx.GameOver))
  }

  /** With no spare left there's nothing to fly in: just the explosion. */
  private def lifeLostFrames(game: Game): Int = if (game.lives > 0) Phase.LifeLost.Frames else Phase.LifeLost.ExplosionFrames

  /** Capsules fall; the paddle catches the ones it touches, and the ones that pass it are lost. */
  private val moveCapsules: Step = State { game =>
    val (caught, missed) = game.capsules.map(_.fallen).partition(_.caughtBy(game.paddle))
    val falling          = missed.filter(_.y - Capsule.Height / 2 <= Board.Height)
    val powered          = caught.map(_.powerUp).foldLeft(game.copy(capsules = falling))(collect)
    (powered, caught.as(Sfx.PowerUp))
  }

  /** Any capsule cancels the paddle's current power first: only one power-up at a time. */
  private def collect(game: Game, powerUp: PowerUp): Game = powerUp match {
    case power: PowerUp.PaddlePower => withPower(game, Some(power))
    case PowerUp.MultiBall          => split(withPower(game, None))
  }

  /**
   * Sets the paddle's power: the longer paddle widens it (around its centre), anything else gives the normal
   * width. Without sticky, balls still resting on the paddle are released, or nothing could ever free them.
   */
  private def withPower(game: Game, power: Option[PowerUp.PaddlePower]): Game = {
    val width = if (power.contains(PowerUp.Wide)) Paddle.WideWidth else Paddle.Width
    val balls = if (power.contains(PowerUp.Sticky)) game.balls else game.balls.map(released(game.paddle))
    game.copy(power = power, paddle = game.paddle.resized(width), balls = balls)
  }

  private def split(game: Game): Game = game.copy(balls = game.balls.flatMap(splitBall).take(MaxBalls))

  /** Five balls fanned out around this one's direction (straight up for a ball resting on the paddle). */
  private def splitBall(ball: Ball): List[Ball] = {
    val direction = if (ball.isStuck) 0.0 else ball.direction
    val speed     = math.max(ball.speed, Ball.StartSpeed)
    SplitAngles.map(angle => ball.copy(stuck = None, idleBounces = 0).withDirection(direction + angle, speed))
  }

  /** One bullet from each cannon. */
  private def shots(paddle: Paddle): List[Bullet] =
    List(Bullet(paddle.x + CannonInset, Paddle.Y), Bullet(paddle.x + paddle.width - CannonInset, Paddle.Y))

  /** Bullets fly up; one that reaches a brick hits it and is gone, like one that reaches the top. */
  private val moveBullets: Step = State { game =>
    game.bullets.map(_.moved).foldLeft((game.copy(bullets = Nil), List.empty[Sfx]))(shoot)
  }

  private def shoot(state: (Game, List[Sfx]), bullet: Bullet): (Game, List[Sfx]) = {
    val (game, sounds) = state
    val target         = game.bricks.indexWhere(_.struckBy(bullet))
    if (target >= 0) {
      val (hit, sound) = damage(game, target)
      (hit, sounds :+ sound)
    } else if (bullet.y < Board.HudHeight) (game, sounds)
    else (game.copy(bullets = game.bullets :+ bullet), sounds)
  }

  private val clearWall: Step = State { game =>
    if (game.cleared && game.phase == Phase.Playing) (game.copy(phase = Phase.StageCleared), List(Sfx.Win))
    else (game, Nil)
  }
}
