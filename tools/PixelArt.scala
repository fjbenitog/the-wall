//> using scala 2.13.18

import java.awt.image.BufferedImage
import java.io.{ByteArrayInputStream, File}
import java.net.URI
import java.net.URLEncoder
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.charset.StandardCharsets.UTF_8
import javax.imageio.ImageIO

/**
 * Turns the city photos from Wikimedia Commons into the game's 16-bit style backgrounds. Not part of the
 * game: run it once from the project root to (re)make the pictures in src/main/resources/backgrounds:
 *
 *   scala-cli run tools/PixelArt.scala
 *
 * For each photo it:
 *   1. downloads a 1600 px wide copy from Commons,
 *   2. crops it to the board's 4:3 shape around the landmark,
 *   3. shrinks it to 400x300 by averaging each block of pixels (in the game every pixel becomes a 2x2 square),
 *   4. picks the 64 colours that best fit this photo (k-means), like the small palettes of 16-bit consoles,
 *   5. maps each pixel to one of them with ordered (Bayer) dithering, the checkerboard pattern old games used
 *      to fake the colours in between.
 *
 * Authors and licences of the photos are in src/main/resources/backgrounds/CREDITS.txt.
 */
object PixelArt {

  /**
   * Where to crop: the 4:3 crop is centred on (`centreX`, `centreY`), as fractions of the photo's width and
   * height, and is `zoom` times the biggest 4:3 crop that fits (1 = as much of the photo as possible).
   */
  final case class Source(city: String, file: String, centreX: Double = 0.5, centreY: Double = 0.5, zoom: Double = 1)

  val Sources: List[Source] = List(
    Source("london", "Palace of Westminster at sunset.jpg", centreX = 0.55, centreY = 0.4, zoom = 0.7),
    Source("paris", "Eiffel tower from trocadero.jpg"),
    Source("rome", "Colosseum Roma 2009.jpg"),
    Source("barcelona", "Barcelona - Plaça de Gaudí - View SW on La Sagrada Família - Nativity façade VII.jpg",
      centreX = 0.47, centreY = 0.4, zoom = 0.68),
    Source("sydney", "Sydney Opera House and Harbour Bridge Dusk (3) 2019-06-21.jpg", centreX = 0.32, centreY = 0.6, zoom = 0.8),
    Source("newyork", "Empire Freedom Liberty (19171048901).jpg")
  )

  val Width: Int  = 400
  val Height: Int = 300

  val Colours: Int = 64

  /** How far (0-255) the dithering may push a channel before picking the nearest colour. */
  val DitherSpread: Double = 14

  type Rgb = Array[Double] // r, g, b, each 0-255

  def main(args: Array[String]): Unit = {
    val out = new File(args.headOption.getOrElse("src/main/resources/backgrounds"))
    out.mkdirs()
    Sources.foreach { source =>
      val picture = pixelArt(crop(download(source.file), source))
      ImageIO.write(picture, "png", new File(out, s"${source.city}.png"))
      println(s"${source.city}.png <- ${source.file}")
      Thread.sleep(2000) // be gentle with Wikimedia
    }
  }

  def pixelArt(photo: BufferedImage): BufferedImage = {
    val pixels  = shrink(photo)
    val palette = kMeans(pixels, Colours)
    render(pixels.zipWithIndex.map { case (rgb, i) => dithered(rgb, i % Width, i / Width, palette) })
  }

  // ---- 1. Download ----

  private val http = HttpClient.newBuilder().followRedirects(HttpClient.Redirect.NORMAL).build()

  /** Special:FilePath redirects to a resized copy of the file. Retries a few times when Wikimedia says it's busy. */
  def download(file: String, attempt: Int = 1): BufferedImage = {
    val name    = URLEncoder.encode(file.replace(' ', '_'), UTF_8).replace("+", "%20")
    val request = HttpRequest
      .newBuilder(URI.create(s"https://commons.wikimedia.org/wiki/Special:FilePath/$name?width=1600"))
      .header("User-Agent", "pixel-art-game-backgrounds/1.0 (hobby project)")
      .build()
    val response = http.send(request, HttpResponse.BodyHandlers.ofByteArray())
    if (response.statusCode() == 200) ImageIO.read(new ByteArrayInputStream(response.body()))
    else if (attempt < 6) { Thread.sleep(10000L * attempt); download(file, attempt + 1) }
    else sys.error(s"$file: HTTP ${response.statusCode()}")
  }

  // ---- 2. Crop ----

  /** The 4:3 part of the photo the source asks for, moved back inside the photo if it sticks out. */
  def crop(photo: BufferedImage, source: Source): BufferedImage = {
    val height = (math.min(photo.getHeight, photo.getWidth * 3 / 4) * source.zoom).toInt
    val width  = height * 4 / 3
    val left   = clamp((photo.getWidth * source.centreX).toInt - width / 2, photo.getWidth - width)
    val top    = clamp((photo.getHeight * source.centreY).toInt - height / 2, photo.getHeight - height)
    photo.getSubimage(left, top, width, height)
  }

  private def clamp(value: Int, max: Int): Int = math.max(0, math.min(max, value))

  // ---- 3. Shrink ----

  /** One colour per picture pixel: the average of the block of photo pixels it covers. Row by row. */
  def shrink(photo: BufferedImage): Array[Rgb] =
    Array.tabulate(Width * Height) { i =>
      val (x, y) = (i % Width, i / Width)
      average(photo, x * photo.getWidth / Width, y * photo.getHeight / Height,
        (x + 1) * photo.getWidth / Width, (y + 1) * photo.getHeight / Height)
    }

  private def average(photo: BufferedImage, x0: Int, y0: Int, x1: Int, y1: Int): Rgb = {
    val sum = Array(0.0, 0.0, 0.0)
    for (y <- y0 until y1; x <- x0 until x1) {
      val rgb = photo.getRGB(x, y)
      sum(0) += (rgb >> 16) & 0xff; sum(1) += (rgb >> 8) & 0xff; sum(2) += rgb & 0xff
    }
    sum.map(_ / ((x1 - x0) * (y1 - y0)))
  }

  // ---- 4. Palette ----

  /**
   * k-means: start from colours spread evenly from darkest to brightest, then repeatedly move each palette
   * colour to the average of the pixels nearest to it.
   */
  def kMeans(pixels: Array[Rgb], k: Int, rounds: Int = 15): Array[Rgb] = {
    val byBrightness = pixels.sortBy(brightness)
    val start        = Array.tabulate(k)(i => byBrightness((i * 2 + 1) * pixels.length / (2 * k)).clone())
    (1 to rounds).foldLeft(start)((palette, _) => improve(pixels, palette))
  }

  private def improve(pixels: Array[Rgb], palette: Array[Rgb]): Array[Rgb] = {
    val groups = pixels.groupBy(nearest(_, palette))
    palette.indices.toArray.map(i => groups.get(i).fold(palette(i))(mean))
  }

  private def mean(colours: Array[Rgb]): Rgb = Array(0, 1, 2).map(c => colours.map(_(c)).sum / colours.length)

  private def brightness(rgb: Rgb): Double = 0.3 * rgb(0) + 0.59 * rgb(1) + 0.11 * rgb(2)

  /** Index of the closest palette colour, weighting green most as the eye does. */
  def nearest(rgb: Rgb, palette: Array[Rgb]): Int =
    palette.indices.minBy { i =>
      val p = palette(i)
      2 * sq(rgb(0) - p(0)) + 4 * sq(rgb(1) - p(1)) + 3 * sq(rgb(2) - p(2))
    }

  private def sq(d: Double): Double = d * d

  // ---- 5. Dither ----

  /** The classic 4x4 ordered dithering matrix: every value 0-15 once, spread as evenly as possible. */
  private val Bayer = Array(Array(0, 8, 2, 10), Array(12, 4, 14, 6), Array(3, 11, 1, 9), Array(15, 7, 13, 5))

  /** Nudges the colour up or down depending on where the pixel sits in the 4x4 pattern, then picks the nearest. */
  def dithered(rgb: Rgb, x: Int, y: Int, palette: Array[Rgb]): Rgb = {
    val offset = ((Bayer(y % 4)(x % 4) + 0.5) / 16 - 0.5) * DitherSpread
    palette(nearest(rgb.map(_ + offset), palette))
  }

  private def render(pixels: Array[Rgb]): BufferedImage = {
    val image = new BufferedImage(Width, Height, BufferedImage.TYPE_INT_RGB)
    pixels.zipWithIndex.foreach { case (rgb, i) => image.setRGB(i % Width, i / Width, packed(rgb)) }
    image
  }

  private def packed(rgb: Rgb): Int = {
    val c = rgb.map(v => math.max(0, math.min(255, math.round(v).toInt)))
    (c(0) << 16) | (c(1) << 8) | c(2)
  }
}
