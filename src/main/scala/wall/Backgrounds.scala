package wall

import java.awt.Color

/**
 * The six cities behind the stages, one per stage in turn (stage 7 is London again). Each is a 16-bit style
 * picture in src/main/resources/backgrounds, made from a Wikimedia Commons photo by tools/PixelArt.scala.
 */
object Backgrounds {

  final case class City(name: String) {
    def picture: String = s"/backgrounds/${name.toLowerCase.filterNot(_ == ' ')}.png"
  }

  val all: Vector[City] = Vector("London", "Paris", "Rome", "Barcelona", "Sydney", "New York").map(City)

  def forStage(stage: Int): City = all(math.floorMod(stage - 1, all.size))

  /** Drawn instead of a city picture that can't be loaded. */
  val Sky: Shape =
    Shape.Rect(0, 0, Board.Width, Board.Height, Fill.VerticalGradient(new Color(15, 20, 45), new Color(40, 10, 60)))
}
