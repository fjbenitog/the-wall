package wall

import scala.swing._

object Main extends SimpleSwingApplication {

  private lazy val panel = new GamePanel(World.init(KeyBindings.load())) // lazy: built on the Swing thread, inside top

  override def top: Frame = new MainFrame {
    title = "The Wall"
    contents = panel
    resizable = false
    pack()
    centerOnScreen()
  }

  override def main(args: Array[String]): Unit = {
    if (isNativeImage) NativeSettings.foreach { case (key, value) => if (System.getProperty(key) == null) System.setProperty(key, value) }
    super.main(args) // starts Swing, so the settings must be in place before
  }

  /** Workarounds for the GraalVM native build on macOS (see docs, section 14):
    * - Swing's macOS look (Aqua) needs a native library that isn't compiled in; the game paints itself, so Metal looks the same.
    * - JDK 25 calls the HarfBuzz text shaper through the foreign-function API, which can't find it in a native binary. */
  private val NativeSettings: Map[String, String] = Map(
    "swing.defaultlaf"    -> "javax.swing.plaf.metal.MetalLookAndFeel",
    "sun.font.layout.ffm" -> "false"
  )

  private def isNativeImage: Boolean = System.getProperty("org.graalvm.nativeimage.imagecode") != null

  override def startup(args: Array[String]): Unit = {
    super.startup(args)
    panel.start()
  }
}
