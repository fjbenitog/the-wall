package wall

/** Size of the playing area, in pixels. */
object Board {
  val Width: Int     = 800
  val Height: Int    = 600
  val HudHeight: Int = 50
}

sealed trait Phase
object Phase {
  case object Title    extends Phase
  case object Serve    extends Phase // ball resting on the paddle, waiting for launch
  case object Playing  extends Phase
  case object Paused   extends Phase
  case object GameOver extends Phase

  /**
   * The last ball fell: the paddle explodes and, if lives are left, the spare one flies down from the HUD to
   * take its place. Nothing else moves; `frame` counts the animation's frames, then the game serves again, or
   * it's game over when that was the last life.
   */
  final case class LifeLost(frame: Int) extends Phase
  object LifeLost {
    val ExplosionFrames: Int = 45 // the paddle's pieces fly and fade
    val FlightStart: Int     = 25 // the spare paddle leaves the HUD...
    val FlightEnd: Int       = 80 // ...and lands where the new paddle goes
    val Frames: Int          = 90 // then serve (1.5 s in all); on the last life, game over after the explosion
  }

  /** Every breakable brick is gone; SPACE starts the next stage. */
  case object StageCleared extends Phase

  /** Key redefinition screen. `left` is set once the first key has been chosen. */
  final case class RedefineKeys(left: Option[scala.swing.event.Key.Value], error: Option[String]) extends Phase
}

/** Sound effects the game logic asks for. The logic only names them; the shell plays them. */
sealed trait Sfx
object Sfx {
  case object Launch    extends Sfx
  case object WallHit   extends Sfx
  case object PaddleHit extends Sfx
  case object BrickHit  extends Sfx // a brick broke
  case object Crack     extends Sfx // a tough brick took a hit but is still there
  case object Clank     extends Sfx // the ball bounced off an unbreakable brick
  case object LifeLost  extends Sfx
  case object Respawn   extends Sfx // the spare paddle landed after a life was lost
  case object GameOver  extends Sfx
  case object Win       extends Sfx // stage cleared
  case object PowerUp   extends Sfx // the paddle caught a capsule
  case object Laser     extends Sfx // the laser paddle fired

  val all: List[Sfx] = List(Launch, WallHit, PaddleHit, BrickHit, Crack, Clank, LifeLost, Respawn, GameOver, Win, PowerUp, Laser)
}

/**
 * `width` is Paddle.Width, or Paddle.WideWidth with the longer paddle power-up. `velocity` is how far it moved
 * last frame (negative to the left): holding a key speeds it up, so it has to remember.
 */
final case class Paddle(x: Double, width: Double = Paddle.Width, velocity: Double = 0) {
  def centerX: Double = x + width / 2

  /** direction: -1 left, 0 still, +1 right. */
  def move(direction: Int): Paddle = {
    val next = nextVelocity(direction)
    copy(velocity = next).at(x + next)
  }

  /** Still: no speed to carry. */
  def stopped: Paddle = copy(velocity = 0)

  /**
   * Starts at Paddle.Speed and, while the key stays held the same way, gains Paddle.Acceleration per frame up
   * to Paddle.MaxSpeed. Letting go or turning starts again from Paddle.Speed, so a turn doesn't slide.
   */
  private def nextVelocity(direction: Int): Double =
    if (direction == 0) 0
    else if (math.signum(velocity) == direction) direction * math.min(Paddle.MaxSpeed, math.abs(velocity) + Paddle.Acceleration)
    else direction * Paddle.Speed

  /** The same centre with another width, kept inside the board. */
  def resized(newWidth: Double): Paddle = copy(width = newWidth).at(centerX - newWidth / 2)

  private def at(left: Double): Paddle = copy(x = math.max(0, math.min(Board.Width - width, left)))
}

object Paddle {
  val Width: Double        = 100
  val WideWidth: Double    = 150
  val Height: Double       = 14
  val Y: Double            = Board.Height - 40
  val Speed: Double        = 8    // px per frame when a key is pressed...
  val MaxSpeed: Double     = 12   // ...up to this after holding it ~0.45 s
  val Acceleration: Double = 0.15 // px per frame, gained every frame the key stays held

  val centered: Paddle = Paddle((Board.Width - Width) / 2)
}

/**
 * (x, y) is the centre. Velocity is in pixels per frame. prev* is the position before the last move.
 *
 * `idleBounces` counts bounces off walls and unbreakable bricks since this ball last touched the paddle or a
 * breakable brick. GameLogic uses it to nudge a ball caught in an endless loop.
 *
 * `stuck` is set while the ball sits on a sticky paddle: its x offset from the paddle's left edge. It keeps
 * its velocity, so it leaves at its own speed when released.
 */
final case class Ball(
    x: Double,
    y: Double,
    vx: Double,
    vy: Double,
    prevX: Double,
    prevY: Double,
    idleBounces: Int = 0,
    stuck: Option[Double] = None
) {

  def speed: Double = math.hypot(vx, vy)

  def isStuck: Boolean = stuck.isDefined

  /** Angle of the velocity: 0 = straight up, negative = to the left, positive = to the right. */
  def direction: Double = math.atan2(vx, -vy)

  def advance(fraction: Double): Ball =
    copy(x = x + vx * fraction, y = y + vy * fraction, prevX = x, prevY = y)

  /** angle 0 = straight up, negative = to the left, positive = to the right. */
  def withDirection(angle: Double, newSpeed: Double): Ball =
    copy(vx = newSpeed * math.sin(angle), vy = -newSpeed * math.cos(angle))

  def spedUp: Ball = {
    val factor = math.min(speed * Ball.SpeedUp, Ball.MaxSpeed) / speed
    copy(vx = vx * factor, vy = vy * factor)
  }
}

object Ball {
  val Radius: Double     = 7
  val StartSpeed: Double = 5
  val MaxSpeed: Double   = 9 // just above the paddle speed (8), so a fast ball is still catchable
  val SpeedUp: Double    = 1.01 // +1% per brick hit: about 60 hits from start to max speed

  /** Resting on top of the paddle, at its centre. */
  def onPaddle(paddle: Paddle): Ball = at(paddle.centerX)

  /** Resting on top of the paddle at x. */
  def at(x: Double): Ball = {
    val y = Paddle.Y - Radius - 1
    Ball(x, y, 0, 0, x, y)
  }
}

/** What a capsule gives when the paddle catches it. */
sealed trait PowerUp
object PowerUp {
  /**
   * Changes the paddle until a life is lost or the stage ends. Only one power-up at a time: catching any
   * capsule, multi-ball included, cancels the paddle's current power.
   */
  sealed trait PaddlePower extends PowerUp

  case object Laser     extends PaddlePower // SPACE fires two bullets
  case object Sticky    extends PaddlePower // balls stick to the paddle; SPACE releases them
  case object Wide      extends PaddlePower // a longer paddle
  case object MultiBall extends PowerUp     // every ball splits into five, straight away

  val all: List[PowerUp] = List(Laser, MultiBall, Sticky, Wide)
}

/** A power-up falling from a broken brick. (x, y) is its centre. */
final case class Capsule(powerUp: PowerUp, x: Double, y: Double) {

  def fallen: Capsule = copy(y = y + Capsule.Speed)

  def caughtBy(paddle: Paddle): Boolean =
    y + Capsule.Height / 2 >= Paddle.Y && y - Capsule.Height / 2 <= Paddle.Y + Paddle.Height &&
      x + Capsule.Width / 2 >= paddle.x && x - Capsule.Width / 2 <= paddle.x + paddle.width
}

object Capsule {
  val Width: Double  = 36
  val Height: Double = 14
  val Speed: Double  = 2.5 // half the ball's starting speed: easy to see coming
}

/** A laser shot going up. (x, y) is its tip. */
final case class Bullet(x: Double, y: Double) {
  def moved: Bullet = copy(y = y - Bullet.Speed)
}

object Bullet {
  val Speed: Double  = 10 // less than a brick's height per frame, so it can't jump over one
  val Length: Double = 14
}

/** How much a brick can take. */
sealed trait Strength
object Strength {
  case object Unbreakable extends Strength

  /** Breaks when `left` reaches 0. `total` is how many hits it needed when new (for points and drawing). */
  final case class Hits(left: Int, total: Int) extends Strength

  val Normal: Strength = Hits(1, 1)

  def tough(hits: Int): Strength = Hits(hits, hits)
}

/** `bonus`: the power-up it drops when it breaks, if any (hidden until then). */
final case class Brick(x: Double, y: Double, row: Int, strength: Strength = Strength.Normal, bonus: Option[PowerUp] = None) {

  def isUnbreakable: Boolean = strength == Strength.Unbreakable

  /** Points for breaking it: higher rows are worth more, and tough bricks are worth one brick per hit. */
  def points: Int = strength match {
    case Strength.Unbreakable    => 0
    case Strength.Hits(_, total) => math.max(10, (Brick.Rows - row) * 10) * total
  }

  /** The brick after the ball hits it: None if it broke, itself if unbreakable, otherwise one hit weaker. */
  def hit: Option[Brick] = strength match {
    case Strength.Unbreakable                => Some(this)
    case Strength.Hits(left, _) if left <= 1 => None
    case Strength.Hits(left, total)          => Some(copy(strength = Strength.Hits(left - 1, total)))
  }

  /** Circle vs rectangle: closest point of the brick to the ball centre is inside the ball. */
  def touches(ball: Ball): Boolean = {
    val dx = ball.x - math.max(x, math.min(ball.x, x + Brick.Width))
    val dy = ball.y - math.max(y, math.min(ball.y, y + Brick.Height))
    dx * dx + dy * dy <= Ball.Radius * Ball.Radius
  }

  /** The bullet's tip is inside the brick. */
  def struckBy(bullet: Bullet): Boolean =
    bullet.x >= x && bullet.x <= x + Brick.Width && bullet.y >= y && bullet.y <= y + Brick.Height

  def centerX: Double = x + Brick.Width / 2
  def centerY: Double = y + Brick.Height / 2
}

object Brick {
  val Rows: Int      = 6 // rows of the classic wall; generated stages can have more
  val Columns: Int   = 10
  val Gap: Double    = 4
  val Margin: Double = 0 // the wall touches both side walls: the only way behind it is breaking through
  val Top: Double    = 150 // leaves room above the wall for the ball to bounce behind it
  val Height: Double = 22
  val Width: Double  = (Board.Width - 2 * Margin - (Columns - 1) * Gap) / Columns

  /** The brick at a grid cell of the wall. */
  def at(row: Int, column: Int, strength: Strength): Brick =
    Brick(Margin + column * (Width + Gap), Top + row * (Height + Gap), row, strength)
}

/**
 * `balls` is never empty while serving or playing: losing the last one costs a life and serves a new one.
 * `power` is the paddle's current power-up; `capsules` are falling power-ups; `bullets` are laser shots.
 */
final case class Game(
    phase: Phase,
    paddle: Paddle,
    balls: List[Ball],
    bricks: Vector[Brick],
    lives: Int,
    score: Int,
    stage: Int,
    power: Option[PowerUp.PaddlePower] = None,
    capsules: List[Capsule] = Nil,
    bullets: List[Bullet] = Nil
) {

  /** Only breakable bricks count: a stage is cleared when just unbreakable ones are left. */
  def cleared: Boolean = bricks.forall(_.isUnbreakable)

  /** What one hit (from a ball or a bullet) does to the brick at `index`, and its sound. A broken brick drops its power-up. */
  def hitBrick(index: Int): (Game, Sfx) = {
    val brick = bricks(index)
    brick.hit match {
      case None =>
        val broken = copy(
          bricks = bricks.patch(index, Nil, 1),
          score = score + brick.points,
          capsules = capsules ++ brick.bonus.map(Capsule(_, brick.centerX, brick.centerY))
        )
        (broken, Sfx.BrickHit)
      case Some(same) if same.isUnbreakable => (this, Sfx.Clank)
      case Some(damaged)                    => (copy(bricks = bricks.updated(index, damaged)), Sfx.Crack)
    }
  }

  /** Back to serving: a normal paddle with one ball on it, no power-up, nothing falling or flying. */
  def serving: Game = {
    val normal = paddle.resized(Paddle.Width).stopped
    copy(phase = Phase.Serve, paddle = normal, balls = List(Ball.onPaddle(normal)), power = None, capsules = Nil, bullets = Nil)
  }
}

object Game {
  val StartLives: Int = 4

  val newGame: Game = startStage(Game(Phase.Serve, Paddle.centered, Nil, Vector.empty, StartLives, 0, 0), 1)

  val title: Game = newGame.copy(phase = Phase.Title)

  /** Next stage: new wall, paddle back in the middle, ball on it. Score and lives carry on. */
  def nextStage(game: Game): Game = startStage(game, game.stage + 1)

  private def startStage(game: Game, stage: Int): Game =
    game.copy(stage = stage, bricks = Stage.withBonuses(stage, Stage.layout(stage)), paddle = Paddle.centered).serving
}
