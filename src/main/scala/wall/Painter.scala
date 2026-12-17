package wall

import java.awt.{List => _, Shape => _, _}

import cats.Id
import cats.data.Kleisli
import cats.syntax.all._

/**
 * The interpreter: turns shapes into Graphics2D calls.
 *
 * Every Graphics2D call is wrapped as a `Draw` (a Kleisli, i.e. a composable `Graphics2D => Unit`), and
 * drawings are built by chaining them with `*>` and `traverse_`. Nothing is drawn until the caller supplies
 * the Graphics2D with `.run(g)`, so `g` only appears at that edge and inside `op`.
 */
object Painter {

  type Draw = Kleisli[Id, Graphics2D, Unit]

  def paint(shapes: List[Shape]): Draw = antialias *> shapes.traverse_(paintShape)

  /** Lifts one Graphics2D call into a Draw. The only place that sees the Graphics2D. */
  private def op(call: Graphics2D => Unit): Draw = Kleisli[Id, Graphics2D, Unit](call)

  private val antialias: Draw =
    op(_.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)) *>
      op(_.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON))

  private def paintShape(shape: Shape): Draw = shape match {
    case Shape.Rect(x, y, w, h, fill)             => usePaint(fill, y, h) *> op(_.fillRect(x, y, w, h))
    case Shape.RoundRect(x, y, w, h, arc, fill)   => usePaint(fill, y, h) *> op(_.fillRoundRect(x, y, w, h, arc, arc))
    case Shape.Oval(x, y, w, h, fill)             => usePaint(fill, y, h) *> op(_.fillOval(x, y, w, h))
    case Shape.Line(x1, y1, x2, y2, color, width) => useLine(color, width) *> op(_.drawLine(x1, y1, x2, y2))
    case Shape.Text(text, x, y, font, color)      => useText(font, color) *> op(_.drawString(text, x, y))
    case Shape.CenteredText(text, y, font, color) => useText(font, color) *> op(drawCentered(text, y))
    case picture: Shape.Picture                   => paintPicture(picture)
  }

  /** Nearest neighbour scaling keeps every picture pixel a sharp square, which is the whole pixel-art look. */
  private def paintPicture(picture: Shape.Picture): Draw =
    Pictures.load(picture.resource).fold(picture.fallback.traverse_(paintShape)) { image =>
      op(_.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_NEAREST_NEIGHBOR)) *>
        op(drawImage(image, picture))
    }

  private def drawImage(image: Image, picture: Shape.Picture)(g: Graphics2D): Unit = {
    g.drawImage(image, picture.x, picture.y, picture.width, picture.height, null)
    ()
  }

  private def usePaint(fill: Fill, y: Int, height: Int): Draw = op(_.setPaint(toPaint(fill, y, height)))

  private def useLine(color: Color, width: Float): Draw = op(_.setColor(color)) *> op(_.setStroke(new BasicStroke(width)))

  private def useText(font: Font, color: Color): Draw = op(_.setFont(font)) *> op(_.setColor(color))

  /** Needs the font metrics of the real Graphics2D (font already set), so it runs inside `op`. */
  private def drawCentered(text: String, y: Int)(g: Graphics2D): Unit =
    g.drawString(text, (Board.Width - g.getFontMetrics.stringWidth(text)) / 2, y)

  private def toPaint(fill: Fill, y: Int, height: Int): Paint = fill match {
    case Fill.Solid(color)                  => color
    case Fill.VerticalGradient(top, bottom) => new GradientPaint(0, y.toFloat, top, 0, (y + height).toFloat, bottom)
  }
}
