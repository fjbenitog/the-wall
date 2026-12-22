package wall

/**
 * What happens to one ball in one sub-step: it moves, then bounces off the walls, the paddle and the bricks,
 * and gets nudged if it's caught in an endless loop. All plain functions; `move` puts them in order.
 */
object BallRules {

  private val MaxBounceAngle: Double = math.toRadians(60)
  private val MinSteepness: Double   = 0.3

  /** After this many bounces off walls and steel without touching the paddle or a breakable brick, nudge. */
  private val MaxIdleBounces: Int = 10
  private val NudgeAngle: Double  = math.toRadians(12)

  /**
   * One ball's sub-step, in order. Only a brick hit changes the game (the brick breaks or cracks), so the
   * game comes back too. A ball resting on a sticky paddle waits for SPACE.
   */
  def move(fraction: Double, ball: Ball)(game: Game): (Game, (Ball, List[Sfx])) =
    if (ball.isStuck) (game, (ball, Nil))
    else {
      val (offWalls, wallSounds)             = bounceOffWalls(ball.advance(fraction))
      val (offPaddle, paddleSounds)          = bounceOffPaddle(offWalls, game)
      val (afterHit, offBricks, brickSounds) = hitBrick(offPaddle, game)
      (afterHit, (unstick(offBricks), wallSounds ++ paddleSounds ++ brickSounds))
    }

  // ---- Walls ----

  /** Back inside, moving away from the wall it crossed. Forcing the sign (not flipping it) can't trap it in the wall. */
  private def bounceOffWalls(ball: Ball): (Ball, List[Sfx]) = {
    val r = Ball.Radius
    val bounced =
      if (ball.x - r < 0) Some(ball.copy(x = r, vx = math.abs(ball.vx)))
      else if (ball.x + r > Board.Width) Some(ball.copy(x = Board.Width - r, vx = -math.abs(ball.vx)))
      else if (ball.y - r < Board.HudHeight) Some(ball.copy(y = Board.HudHeight + r, vy = math.abs(ball.vy)))
      else None
    bounced.fold((ball, List.empty[Sfx]))(b => (idle(b), List(Sfx.WallHit)))
  }

  // ---- Paddle ----

  /** The further from the centre the ball hits the paddle, the wider the bounce angle. A sticky paddle holds it. */
  private def bounceOffPaddle(ball: Ball, game: Game): (Ball, List[Sfx]) = {
    val paddle = game.paddle
    if (!landsOn(paddle, ball)) (ball, Nil)
    else if (game.power.contains(PowerUp.Sticky)) (stuckOn(paddle, ball), List(Sfx.PaddleHit))
    else (ball.copy(y = Paddle.Y - Ball.Radius, idleBounces = 0).withDirection(bounceAngle(paddle, ball.x), ball.speed), List(Sfx.PaddleHit))
  }

  private def landsOn(paddle: Paddle, ball: Ball): Boolean = {
    val r = Ball.Radius
    ball.vy > 0 &&
    ball.y + r >= Paddle.Y && ball.y - r <= Paddle.Y + Paddle.Height &&
    ball.x >= paddle.x - r && ball.x <= paddle.x + paddle.width + r
  }

  private def bounceAngle(paddle: Paddle, x: Double): Double =
    math.max(-1.0, math.min(1.0, (x - paddle.centerX) / (paddle.width / 2))) * MaxBounceAngle

  /** Resting on the paddle where it landed, keeping its speed for when it's released. */
  private def stuckOn(paddle: Paddle, ball: Ball): Ball = {
    val offset = math.max(0.0, math.min(paddle.width, ball.x - paddle.x))
    Ball.at(paddle.x + offset).copy(vx = ball.vx, vy = ball.vy, stuck = Some(offset))
  }

  /** Balls stuck to a sticky paddle move with it. */
  def carried(paddle: Paddle)(ball: Ball): Ball =
    ball.stuck.fold(ball)(offset => ball.copy(x = paddle.x + offset, prevX = paddle.x + offset))

  /** Leaves at the angle it would have bounced from where it sits, and never slower than a new ball. */
  def released(paddle: Paddle)(ball: Ball): Ball =
    if (!ball.isStuck) ball
    else ball.copy(stuck = None).withDirection(bounceAngle(paddle, ball.x), math.max(ball.speed, Ball.StartSpeed))

  // ---- Bricks ----

  /** Bounces off the first brick it runs into and hits it. Steel is an idle bounce; anything else speeds the ball up. */
  private def hitBrick(ball: Ball, game: Game): (Game, Ball, List[Sfx]) =
    firstHit(game.bricks, ball) match {
      case None => (game, ball, Nil)
      case Some((index, bounced)) =>
        val faster       = if (game.bricks(index).isUnbreakable) idle(bounced) else bounced.spedUp.copy(idleBounces = 0)
        val (after, hit) = game.hitBrick(index)
        (after, faster, List(hit))
    }

  /** The first brick the ball touches while moving into it: its index, and the ball bounced off it. */
  private def firstHit(bricks: Vector[Brick], ball: Ball): Option[(Int, Ball)] =
    bricks.iterator.zipWithIndex
      .flatMap { case (brick, index) => bounceOff(brick, ball).map((index, _)) }
      .nextOption()

  /**
   * None if the ball doesn't touch the brick, or only grazes it while already moving away (no hit then: a
   * graze over several sub-steps must not count as several hits).
   *
   * Otherwise the ball goes back to where it was before this step (free space) and its speed is reflected off
   * the brick: v - 2(v·n)n. The normal n goes from the brick's closest point to where the ball came from:
   * straight out of a side for a side hit, diagonal for a corner hit.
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

  // ---- Keeping the ball moving ----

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
  private def unstick(ball: Ball): Ball =
    if (ball.idleBounces < MaxIdleBounces) ball
    else steepEnough(rotated(ball, NudgeAngle)).copy(idleBounces = 0)

  private def rotated(ball: Ball, angle: Double): Ball = {
    val (cos, sin) = (math.cos(angle), math.sin(angle))
    ball.copy(vx = ball.vx * cos - ball.vy * sin, vy = ball.vx * sin + ball.vy * cos)
  }
}
