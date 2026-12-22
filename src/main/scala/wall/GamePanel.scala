package wall

import java.awt.event.ActionEvent
import javax.swing.Timer

import scala.swing._
import scala.swing.event.{KeyPressed, KeyReleased}
import scala.util.Random

/**
 * The runtime (the only impure part, like Elm's runtime): turns Swing key events and timer ticks into
 * Events, runs the pure World.update, keeps the resulting World, performs the Effects, makes the music
 * match World.music(world) and redraws Renderer.view(world). It contains no game rules.
 */
final class GamePanel(initial: World) extends Panel {

  private val sound = new SoundPlayer
  private val music = new MusicPlayer

  /** The single piece of mutable state. Only touched on the Swing thread (timer and key events run there). */
  private var world: World = initial

  private val timer = new Timer(1000 / 60, (_: ActionEvent) => dispatch(Event.Tick))

  preferredSize = new Dimension(Board.Width, Board.Height)
  focusable = true
  listenTo(keys)

  reactions += {
    case KeyPressed(_, key, _, _)  => dispatch(Event.KeyDown(key))
    case KeyReleased(_, key, _, _) => dispatch(Event.KeyUp(key))
  }

  def start(): Unit = {
    requestFocusInWindow()
    timer.start()
  }

  override def paintComponent(g: Graphics2D): Unit = {
    super.paintComponent(g)
    Painter.paint(Renderer.view(world)).run(g)
  }

  private def dispatch(event: Event): Unit = {
    val (next, effects) = World.update(event).run(world).value
    world = next
    effects.distinct.foreach(perform)
    music.play(World.music(world))
    repaint()
    java.awt.Toolkit.getDefaultToolkit.sync() // smoother animation on some platforms
  }

  private def perform(effect: Effect): Unit = effect match {
    case Effect.Play(sfx)         => sound.play(sfx)
    case Effect.SaveKeys(keys)    => KeyBindings.save(keys)
    case Effect.RandomLaunchAngle => dispatch(Event.Launch(math.toRadians(Random.between(-30.0, 30.0))))
  }
}
