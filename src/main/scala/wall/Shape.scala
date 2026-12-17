package wall

import java.awt.{Color, Font}

/** How a shape is filled. A gradient goes from the top of the shape to its bottom. */
sealed trait Fill
object Fill {
  final case class Solid(color: Color)                         extends Fill
  final case class VerticalGradient(top: Color, bottom: Color) extends Fill
}

/**
 * A drawing described as data. The renderer builds a List[Shape] from the game (pure, testable),
 * and the Painter is the only code that touches Graphics2D. Every shape carries its own colour and
 * font, so nothing depends on what the previous shape left set in the Graphics2D.
 */
sealed trait Shape
object Shape {
  final case class Rect(x: Int, y: Int, width: Int, height: Int, fill: Fill)                 extends Shape
  final case class RoundRect(x: Int, y: Int, width: Int, height: Int, arc: Int, fill: Fill)  extends Shape
  final case class Oval(x: Int, y: Int, width: Int, height: Int, fill: Fill)                 extends Shape
  final case class Line(x1: Int, y1: Int, x2: Int, y2: Int, color: Color, width: Float = 1f) extends Shape
  final case class Text(text: String, x: Int, y: Int, font: Font, color: Color)              extends Shape

  /**
   * A picture from the game's resources (e.g. "/backgrounds/paris.png"), stretched over the given area with
   * hard square pixels. If it can't be loaded, `fallback` is drawn instead.
   */
  final case class Picture(resource: String, x: Int, y: Int, width: Int, height: Int, fallback: List[Shape]) extends Shape

  /** Centred horizontally on the board. The Painter measures it, because only a Graphics2D knows text widths. */
  final case class CenteredText(text: String, y: Int, font: Font, color: Color) extends Shape
}
