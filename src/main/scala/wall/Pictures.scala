package wall

import java.awt.image.BufferedImage

import javax.imageio.ImageIO

import scala.collection.mutable
import scala.util.Try

/**
 * Loads pictures from the game's resources, each one only once. Used by the Painter (the runtime), so the
 * Renderer stays pure: it only names the picture it wants. A missing or broken picture is None, and the
 * Painter draws the picture's fallback instead.
 */
object Pictures {

  private val cache = mutable.Map.empty[String, Option[BufferedImage]]

  def load(resource: String): Option[BufferedImage] = cache.getOrElseUpdate(resource, read(resource))

  private def read(resource: String): Option[BufferedImage] =
    Option(getClass.getResource(resource)).flatMap(url => Try(ImageIO.read(url)).toOption).flatMap(Option(_))
}
