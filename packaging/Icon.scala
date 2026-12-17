//> using scala 2.13.18
// Draws the app icon (bricks, ball, paddle on the game's night sky). Run by packaging/make-icons.sh, which
// also makes the macOS .icns from it: scala-cli run packaging/Icon.scala -- <png 1024x1024> <ico 256x256>
import java.awt._
import java.awt.image.BufferedImage
import java.io.{ByteArrayOutputStream, File}
import java.nio.ByteBuffer
import java.nio.ByteOrder.LITTLE_ENDIAN
import java.nio.file.Files
import javax.imageio.ImageIO

object Icon {
  def main(args: Array[String]): Unit = {
    val icon = draw(1024)
    ImageIO.write(icon, "png", new File(args(0)))
    Files.write(new File(args(1)).toPath, ico(scaled(icon, 256)))
  }

  private def draw(size: Int): BufferedImage = {
    val image = new BufferedImage(size, size, BufferedImage.TYPE_INT_ARGB)
    val g = image.createGraphics()
    g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON)
    // macOS icon grid: a rounded square inset ~10%
    val (inset, side, arc) = (100, 824, 185)
    g.setPaint(new GradientPaint(0, inset, new Color(15, 20, 45), 0, inset + side, new Color(40, 10, 60)))
    g.fillRoundRect(inset, inset, side, side, arc, arc)
    g.setClip(new geom.RoundRectangle2D.Double(inset, inset, side, side, arc, arc))
    val colours = Vector(new Color(230, 60, 60), new Color(240, 150, 40), new Color(240, 220, 60), new Color(70, 200, 90))
    val (columns, gap, brickH, top) = (5, 10, 62, 210)
    val brickW = (side - gap * (columns + 1)) / columns
    for (row <- colours.indices; column <- 0 until columns if !(row == 3 && column == 1)) {
      val x = inset + gap + column * (brickW + gap)
      val y = top + row * (brickH + gap)
      g.setColor(colours(row)); g.fillRoundRect(x, y, brickW, brickH, 14, 14)
      g.setColor(new Color(255, 255, 255, 70)); g.fillRoundRect(x + 6, y + 6, brickW - 12, 12, 8, 8)
    }
    g.setColor(Color.WHITE); g.fillOval(560, 600, 70, 70)
    g.setColor(new Color(120, 200, 255)); g.fillRoundRect(380, 790, 280, 44, 30, 30)
    g.dispose()
    image
  }

  private def scaled(image: BufferedImage, size: Int): BufferedImage = {
    val small = new BufferedImage(size, size, BufferedImage.TYPE_INT_ARGB)
    val g     = small.createGraphics()
    g.setRenderingHint(RenderingHints.KEY_INTERPOLATION, RenderingHints.VALUE_INTERPOLATION_BICUBIC)
    g.drawImage(image, 0, 0, size, size, null)
    g.dispose()
    small
  }

  /** A Windows .ico with one 256x256 image stored as PNG (allowed since Windows Vista): a 6-byte header, one 16-byte entry, the PNG. */
  private def ico(image: BufferedImage): Array[Byte] = {
    val png = new ByteArrayOutputStream()
    ImageIO.write(image, "png", png)
    val bytes  = png.toByteArray
    val header = ByteBuffer.allocate(22).order(LITTLE_ENDIAN)
    header.putShort(0).putShort(1).putShort(1)                    // reserved, type 1 = icon, 1 image
    header.put(0.toByte).put(0.toByte).put(0.toByte).put(0.toByte) // 0 means 256 wide and high, no palette, reserved
    header.putShort(1).putShort(32).putInt(bytes.length).putInt(22) // planes, bits per pixel, size, offset
    header.array() ++ bytes
  }
}
