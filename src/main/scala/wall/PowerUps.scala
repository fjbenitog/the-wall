package wall

import cats.syntax.all._

/** Falling capsules, the powers they give the paddle, multi-ball and the laser. */
object PowerUps {

  /** Multi-ball: each ball becomes five, fanned out around its direction. Never more than MaxBalls. */
  private val SplitAngles: List[Double] = List(-30, -15, 0, 15, 30).map(math.toRadians(_))
  private val MaxBalls: Int             = 15

  /** Laser bullets leave from the cannons, this far in from each end of the paddle. */
  private val CannonInset: Double = 10

  // ---- Capsules ----

  /** Capsules fall; the paddle catches the ones it touches, and the ones that pass it are lost. */
  def moveCapsules(game: Game): (Game, List[Sfx]) = {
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
    val balls = if (power.contains(PowerUp.Sticky)) game.balls else game.balls.map(BallRules.released(game.paddle))
    game.copy(power = power, paddle = game.paddle.resized(width), balls = balls)
  }

  private def split(game: Game): Game = game.copy(balls = game.balls.flatMap(splitBall).take(MaxBalls))

  /** Five balls fanned out around this one's direction (straight up for a ball resting on the paddle). */
  private def splitBall(ball: Ball): List[Ball] = {
    val direction = if (ball.isStuck) 0.0 else ball.direction
    val speed     = math.max(ball.speed, Ball.StartSpeed)
    SplitAngles.map(angle => ball.copy(stuck = None, idleBounces = 0).withDirection(direction + angle, speed))
  }

  // ---- SPACE while playing ----

  /** Releases the balls stuck to a sticky paddle, or fires the laser if no shot is still flying. */
  def action(game: Game): (Game, List[Sfx]) =
    if (game.balls.exists(_.isStuck)) (game.copy(balls = game.balls.map(BallRules.released(game.paddle))), List(Sfx.Launch))
    else if (game.power.contains(PowerUp.Laser) && game.bullets.isEmpty) (game.copy(bullets = shots(game.paddle)), List(Sfx.Laser))
    else (game, Nil)

  /** One bullet from each cannon. */
  private def shots(paddle: Paddle): List[Bullet] =
    List(Bullet(paddle.x + CannonInset, Paddle.Y), Bullet(paddle.x + paddle.width - CannonInset, Paddle.Y))

  // ---- Laser bullets ----

  /** Bullets fly up; one that reaches a brick hits it and is gone, like one that reaches the top. */
  def moveBullets(game: Game): (Game, List[Sfx]) =
    game.bullets.map(_.moved).foldLeft((game.copy(bullets = Nil), List.empty[Sfx]))(shoot)

  private def shoot(state: (Game, List[Sfx]), bullet: Bullet): (Game, List[Sfx]) = {
    val (game, sounds) = state
    val target         = game.bricks.indexWhere(_.struckBy(bullet))
    if (target >= 0) {
      val (hit, sound) = game.hitBrick(target)
      (hit, sounds :+ sound)
    } else if (bullet.y < Board.HudHeight) (game, sounds)
    else (game.copy(bullets = game.bullets :+ bullet), sounds)
  }
}
