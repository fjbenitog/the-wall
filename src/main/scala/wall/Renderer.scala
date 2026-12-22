package wall

import java.awt.{Color, Font}

import wall.Fill._
import wall.Shape._

/** Pure: describes what the screen looks like, as a list of shapes. Painter draws them. */
object Renderer {

  private val RowColors: Vector[Color] = Vector(
    new Color(231, 76, 60),  // red
    new Color(230, 126, 34), // orange
    new Color(241, 196, 15), // yellow
    new Color(46, 204, 113), // green
    new Color(52, 152, 219), // blue
    new Color(155, 89, 182)  // purple
  )

  private val Gold  = new Color(255, 210, 80)
  private val Green = new Color(120, 255, 140)
  private val Steel = new Color(150, 156, 168)
  private val CrackColor = new Color(30, 20, 20, 210)
  private val Faint = Color.LIGHT_GRAY

  private val HudFont   = new Font(Font.MONOSPACED, Font.BOLD, 20)
  private val BigFont   = new Font(Font.SANS_SERIF, Font.BOLD, 56)
  private val TextFont  = new Font(Font.SANS_SERIF, Font.PLAIN, 22)
  private val SmallFont = new Font(Font.SANS_SERIF, Font.PLAIN, 16)

  /** Dark rounded box behind the menu texts. */
  private val panel: Shape = RoundRect(80, 150, Board.Width - 160, 300, 30, Solid(new Color(0, 0, 0, 170)))

  /** Elm's view: what the screen looks like for this world, as shapes drawn back to front. */
  def view(world: World): List[Shape] = scene(world.game, world.showBonuses) ++ overlay(world) ++ musicOff(world)

  /** The game itself; on the menus, the fresh game waiting behind them. */
  private def scene(game: Game, showBonuses: Boolean): List[Shape] =
    background(game) ++
      hud(game) ++
      game.bricks.toList.flatMap(brick) ++
      (if (showBonuses) game.bricks.toList.flatMap(bonusBadge) else Nil) ++
      player(game) ++
      game.capsules.flatMap(capsule) ++
      game.bullets.map(bullet) ++
      visibleBalls(game)

  /** The stage's city, dimmed a little so the bricks, ball and paddle stand out against it. */
  private def background(game: Game): List[Shape] = {
    val city = Backgrounds.forStage(game.stage)
    List(Picture(city.picture, 0, 0, Board.Width, Board.Height, List(Backgrounds.Sky)), Dim)
  }

  private val Dim: Shape = Rect(0, 0, Board.Width, Board.Height, Solid(new Color(0, 0, 0, 70)))

  private def hud(game: Game): List[Shape] =
    List(
      Rect(0, 0, Board.Width, Board.HudHeight, Solid(new Color(0, 0, 0, 120))),
      Line(0, Board.HudHeight, Board.Width, Board.HudHeight, new Color(120, 130, 200)),
      Text(f"SCORE ${game.score}%05d", 20, 32, HudFont, Color.WHITE),
      Text(s"STAGE ${game.stage}", 290, 32, HudFont, Gold),
      Text("LIVES", Board.Width - 200, 32, HudFont, Color.WHITE)
    ) ++ List.tabulate(spares(game))(life)

  /** The HUD shows the spare paddles, the ones left to use: the paddle in play is one of the lives. */
  private def spares(game: Game): Int = math.max(0, game.lives - 1)

  /** A spare is a small copy of the paddle: same shape (about 4:1) and colours, centred on the HUD text. */
  private def life(index: Int): Shape = RoundRect(lifeX(index), LifeY, LifeWidth, LifeHeight, 7, PaddleFill)

  private def lifeX(index: Int): Int = Board.Width - 120 + index * 38
  private val LifeY      = 20
  private val LifeWidth  = 30
  private val LifeHeight = 8

  /**
   * The paddle; while a life is being lost, its explosion and the spare paddle flying in from the HUD. After
   * game over there is none: the last one exploded.
   */
  private def player(game: Game): List[Shape] = game.phase match {
    case Phase.LifeLost(frame) => explosion(game.paddle, frame) ++ (if (game.lives > 0) spare(game, frame) else Nil)
    case Phase.GameOver        => Nil
    case _                     => paddle(game.paddle, game.power)
  }

  // ---- Losing a life: everything is worked out from the frame number, so nothing extra is kept in the game ----

  /** A flash, then the paddle's pieces flying up and out, falling back and fading. */
  private def explosion(paddle: Paddle, frame: Int): List[Shape] =
    if (frame >= Phase.LifeLost.ExplosionFrames) Nil
    else flash(paddle, frame) ++ List.tabulate(Pieces)(piece(paddle, frame))

  private val Pieces      = 18
  private val FlashFrames = 14
  private val Gravity     = 0.22

  private def flash(paddle: Paddle, frame: Int): List[Shape] =
    if (frame >= FlashFrames) Nil
    else {
      val fade   = 1 - frame.toDouble / FlashFrames
      val radius = (12 + frame * 6).toInt
      val (cx, cy) = (paddle.centerX.toInt, (Paddle.Y + Paddle.Height / 2).toInt)
      List(
        Oval(cx - radius * 2, cy - radius, radius * 4, radius * 2, Solid(withAlpha(FlashOrange, 180 * fade))),
        Oval(cx - radius, cy - radius / 2, radius * 2, radius, Solid(withAlpha(Color.WHITE, 230 * fade)))
      )
    }

  /**
   * Piece `i` starts on its own part of the paddle and flies out at an angle that follows where it was (left
   * pieces go left), from 20 to 160 degrees above the horizontal, at a speed that varies from piece to piece.
   */
  private def piece(paddle: Paddle, frame: Int)(i: Int): Shape = {
    val along   = (i + 0.5) / Pieces
    val angle   = math.toRadians(160 - 140 * along)
    val speed   = 2.5 + (i * 7 % 5) * 0.9
    val t       = frame.toDouble
    val x       = paddle.x + along * paddle.width + math.cos(angle) * speed * t
    val y       = Paddle.Y + Paddle.Height / 2 - math.sin(angle) * speed * t + Gravity * t * t / 2
    val size    = 4 + i % 3 * 2
    val fade    = 1 - t / Phase.LifeLost.ExplosionFrames
    val colour  = Vector(PaddleTop, PaddleBottom, FlashOrange)(i % 3)
    Rect(x.toInt - size / 2, y.toInt - size / 2, size, size * 2 / 3 + 1, Solid(withAlpha(colour, 255 * fade)))
  }

  /**
   * The last spare paddle: it waits in its HUD slot, then flies to where the new paddle goes, growing to full
   * size, with a short fading trail behind it. `lives` already counts it as the paddle in play.
   */
  private def spare(game: Game, frame: Int): List[Shape] = {
    val from     = RoundRect(lifeX(spares(game)), LifeY, LifeWidth, LifeHeight, 7, PaddleFill)
    val landing  = game.paddle.resized(Paddle.Width) // where `serving` puts the new paddle
    val to       = RoundRect(landing.x.toInt, Paddle.Y.toInt, Paddle.Width.toInt, Paddle.Height.toInt, 12, PaddleFill)
    val progress = flightProgress(frame)
    val flying   = progress > 0 && progress < 1
    val trail    = if (flying) List(3, 2, 1).map(ghost(from, to, frame)) else Nil
    trail :+ between(from, to, progress)
  }

  /** Where the spare paddle was `back` steps ago, fainter the further back. */
  private def ghost(from: RoundRect, to: RoundRect, frame: Int)(back: Int): RoundRect =
    between(from, to, flightProgress(frame - back * 2)).copy(fill = Solid(withAlpha(PaddleTop, 130 - back * 30)))

  /** 0 before the flight, 1 after it, easing in and out in between (smoothstep). */
  private def flightProgress(frame: Int): Double = {
    val t = (frame - Phase.LifeLost.FlightStart).toDouble / (Phase.LifeLost.FlightEnd - Phase.LifeLost.FlightStart)
    val c = math.max(0, math.min(1, t))
    c * c * (3 - 2 * c)
  }

  private def between(from: RoundRect, to: RoundRect, p: Double): RoundRect = {
    def mix(a: Int, b: Int): Int = (a + (b - a) * p).round.toInt
    RoundRect(mix(from.x, to.x), mix(from.y, to.y), mix(from.width, to.width), mix(from.height, to.height), mix(from.arc, to.arc), to.fill)
  }

  private def withAlpha(colour: Color, alpha: Double): Color =
    new Color(colour.getRed, colour.getGreen, colour.getBlue, math.max(0, math.min(255, alpha.toInt)))

  private val FlashOrange = new Color(255, 170, 60)

  /**
   * Normal bricks: the row colour with a bevel. Unbreakable: grey steel with rivets. Tough bricks: an inner
   * frame, and the more hits they have taken, the darker they get and the more cracks they show.
   */
  private def brick(brick: Brick): List[Shape] = brick.strength match {
    case Strength.Unbreakable =>
      bevelled(brick, Steel) ++ rivets(brick)
    case Strength.Hits(left, total) =>
      val damage = total - left
      bevelled(brick, darken(RowColors(brick.row % RowColors.size), damage)) ++ frame(brick, total) ++ cracks(brick, damage)
  }

  /** A flat rectangle plus a light top/left edge and a dark bottom/right edge for a simple 3D look. */
  private def bevelled(brick: Brick, color: Color): List[Shape] = {
    val (x, y, w, h) = bounds(brick)
    List(
      Rect(x, y, w, h, Solid(color)),
      Rect(x, y, w, 3, Solid(color.brighter())),
      Rect(x, y, 3, h, Solid(color.brighter())),
      Rect(x, y + h - 3, w, 3, Solid(color.darker())),
      Rect(x + w - 3, y, 3, h, Solid(color.darker()))
    )
  }

  private def bounds(brick: Brick): (Int, Int, Int, Int) =
    (brick.x.toInt, brick.y.toInt, Brick.Width.toInt, Brick.Height.toInt)

  /** A dark screw head near each corner. */
  private def rivets(brick: Brick): List[Shape] = {
    val (x, y, w, h) = bounds(brick)
    List((x + 5, y + 5), (x + w - 10, y + 5), (x + 5, y + h - 10), (x + w - 10, y + h - 10))
      .map { case (rx, ry) => Oval(rx, ry, 5, 5, Solid(new Color(70, 74, 82))) }
  }

  /** An inner rectangle outline that marks a brick needing more than one hit. */
  private def frame(brick: Brick, total: Int): List[Shape] =
    if (total <= 1) Nil
    else {
      val (x, y, w, h) = bounds(brick)
      val (l, t, r, b) = (x + 6, y + 6, x + w - 7, y + h - 7)
      val color        = new Color(255, 255, 255, 110)
      List(Line(l, t, r, t, color, 2f), Line(r, t, r, b, color, 2f), Line(r, b, l, b, color, 2f), Line(l, b, l, t, color, 2f))
    }

  /** One more crack for every hit taken. Each crack is a few line segments in brick-relative coordinates. */
  private def cracks(brick: Brick, damage: Int): List[Shape] = {
    val (x, y, w, h) = bounds(brick)
    CrackPatterns.take(damage).flatten.map { case ((fx1, fy1), (fx2, fy2)) =>
      Line(x + (fx1 * w).toInt, y + (fy1 * h).toInt, x + (fx2 * w).toInt, y + (fy2 * h).toInt, CrackColor, 2f)
    }
  }

  private val CrackPatterns: List[List[((Double, Double), (Double, Double))]] = List(
    List(((0.22, 0.0), (0.30, 0.40)), ((0.30, 0.40), (0.24, 0.75)), ((0.30, 0.40), (0.42, 0.55)), ((0.24, 0.75), (0.30, 1.0))),
    List(((0.78, 1.0), (0.68, 0.60)), ((0.68, 0.60), (0.76, 0.30)), ((0.68, 0.60), (0.56, 0.48)), ((0.76, 0.30), (0.70, 0.0))),
    List(((0.45, 0.0), (0.50, 0.35)), ((0.50, 0.35), (0.58, 0.70)), ((0.58, 0.70), (0.52, 1.0)))
  )

  /** 15% darker for every hit taken. */
  private def darken(color: Color, damage: Int): Color = {
    val f = math.pow(0.85, damage)
    new Color((color.getRed * f).toInt, (color.getGreen * f).toInt, (color.getBlue * f).toInt)
  }

  /** The paddle shows its power: red cannons at both ends for the laser, a green top for sticky. */
  private def paddle(paddle: Paddle, power: Option[PowerUp.PaddlePower]): List[Shape] = {
    val (x, y, w) = (paddle.x.toInt, Paddle.Y.toInt, paddle.width.toInt)
    val body      = RoundRect(x, y, w, Paddle.Height.toInt, 12, PaddleFill)
    body :: (power match {
      case Some(PowerUp.Laser)  => List(Rect(x + 6, y - 6, 8, 10, Solid(LaserRed)), Rect(x + w - 14, y - 6, 8, 10, Solid(LaserRed)))
      case Some(PowerUp.Sticky) => List(RoundRect(x + 4, y - 1, w - 8, 5, 4, Solid(StickyGreen)))
      case Some(PowerUp.Wide)   => Nil // its length says it all
      case None                 => Nil
    })
  }

  private val PaddleTop    = new Color(220, 230, 255)
  private val PaddleBottom = new Color(90, 110, 190)
  private val PaddleFill   = VerticalGradient(PaddleTop, PaddleBottom)
  private val LaserRed    = new Color(235, 60, 50)
  private val StickyGreen = new Color(80, 220, 90)

  /** Each power-up's colour and letter: L laser, M multi-ball, S sticky, E longer (extended) paddle. */
  private def look(powerUp: PowerUp): (Color, String) = powerUp match {
    case PowerUp.Laser     => (LaserRed, "L")
    case PowerUp.MultiBall => (new Color(60, 130, 240), "M")
    case PowerUp.Sticky    => (StickyGreen, "S")
    case PowerUp.Wide      => (new Color(255, 150, 40), "E")
  }

  /** A falling power-up: a pill in its colour with its letter. */
  private def capsule(capsule: Capsule): List[Shape] = pill(capsule.powerUp, capsule.x, capsule.y, Capsule.Width)

  /** Back door: a small pill on a brick that hides a power-up, showing which one. */
  private def bonusBadge(brick: Brick): List[Shape] = brick.bonus.toList.flatMap(pill(_, brick.centerX, brick.centerY, 24))

  /** A pill centred on (cx, cy), in the power-up's colour, with its letter. */
  private def pill(powerUp: PowerUp, cx: Double, cy: Double, width: Double): List[Shape] = {
    val (color, letter) = look(powerUp)
    val (x, y)          = ((cx - width / 2).toInt, (cy - Capsule.Height / 2).toInt)
    List(
      RoundRect(x, y, width.toInt, Capsule.Height.toInt, Capsule.Height.toInt, VerticalGradient(color.brighter, color.darker)),
      Text(letter, cx.toInt - 4, y + 12, CapsuleFont, Color.WHITE)
    )
  }

  private val CapsuleFont = new Font(Font.SANS_SERIF, Font.BOLD, 13)

  private def bullet(bullet: Bullet): Shape =
    Rect(bullet.x.toInt - 2, bullet.y.toInt, 4, Bullet.Length.toInt, Solid(new Color(255, 240, 150)))

  private def visibleBalls(game: Game): List[Shape] = if (game.phase == Phase.GameOver) Nil else game.balls.flatMap(ball)

  /** A white circle with a small bluish highlight. */
  private def ball(ball: Ball): List[Shape] = {
    val r = Ball.Radius
    List(
      Oval((ball.x - r).toInt, (ball.y - r).toInt, (2 * r).toInt, (2 * r).toInt, Solid(Color.WHITE)),
      Oval((ball.x - r / 3).toInt, (ball.y - r / 3).toInt, r.toInt, r.toInt, Solid(new Color(180, 200, 255)))
    )
  }

  /** Texts over the scene: the menu on a menu screen, or what the player can do in this phase of the game. */
  private def overlay(world: World): List[Shape] = world.screen match {
    case Screen.Title                     => titleMenu(world.bindings)
    case Screen.RedefineKeys(left, error) => redefineMenu(left, error)
    case Screen.InGame                    => gameOverlay(world.game)
  }

  private def titleMenu(keys: KeyBindings): List[Shape] =
    List(
      panel,
      CenteredText("THE WALL", 230, BigFont, Gold),
      CenteredText("Press SPACE to start", 300, TextFont, Color.WHITE),
      CenteredText("Press K to redefine keys", 335, TextFont, Color.WHITE),
      CenteredText(controlsLine(keys), 390, SmallFont, Faint),
      CenteredText(s"You have ${Game.StartLives} lives. Don't let the ball fall!", 420, SmallFont, Faint),
      CenteredText("City pictures based on Wikimedia Commons photos, see CREDITS.txt", 590, SmallFont, Faint)
    )

  private def redefineMenu(left: Option[scala.swing.event.Key.Value], error: Option[String]): List[Shape] =
    List(
      panel,
      CenteredText("REDEFINE KEYS", 220, BigFont, Gold),
      CenteredText(redefinePrompt(left), 290, TextFont, Color.WHITE),
      CenteredText("ESC to cancel", 380, SmallFont, Faint)
    ) ++ error.map(CenteredText(_, 330, SmallFont, new Color(255, 120, 120)))

  private def gameOverlay(game: Game): List[Shape] = game.phase match {
    case Phase.Serve =>
      List(
        CenteredText(s"STAGE ${game.stage} - ${Backgrounds.forStage(game.stage).name.toUpperCase}", 395, TextFont, Gold),
        CenteredText("Press SPACE to launch", 430, TextFont, Color.WHITE)
      )
    case Phase.Paused =>
      List(
        panel,
        CenteredText("PAUSED", 270, BigFont, Color.WHITE),
        CenteredText("Press P to continue", 330, TextFont, Color.WHITE)
      )
    case Phase.GameOver =>
      List(
        panel,
        CenteredText("GAME OVER", 250, BigFont, new Color(255, 90, 90)),
        CenteredText(s"Score: ${game.score}    Stage: ${game.stage}", 310, TextFont, Color.WHITE),
        CenteredText("SPACE to play again, ESC for menu", 360, SmallFont, Faint)
      )
    case Phase.StageCleared =>
      List(
        panel,
        CenteredText(s"STAGE ${game.stage} CLEAR!", 250, BigFont, Green),
        CenteredText(s"Score: ${game.score}", 310, TextFont, Color.WHITE),
        CenteredText(s"SPACE for stage ${game.stage + 1}", 360, TextFont, Color.WHITE)
      )
    case Phase.Playing | Phase.LifeLost(_) =>
      Nil
  }

  private def redefinePrompt(left: Option[scala.swing.event.Key.Value]): String =
    left.fold("Press the key for LEFT")(l => s"LEFT = $l.  Now press the key for RIGHT")

  private def controlsLine(keys: KeyBindings): String =
    s"Move: ${keys.left} / ${keys.right}    Launch / fire: SPACE    Pause: P    Music: M    Menu: ESC"

  private def musicOff(world: World): List[Shape] =
    if (world.musicOn) Nil else List(Text("MUSIC OFF", 450, 32, HudFont, Faint))
}
