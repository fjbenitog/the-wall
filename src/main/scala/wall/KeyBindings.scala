package wall

import java.util.prefs.Preferences

import scala.swing.event.Key

/** The two movement keys. They are saved in the user's Java preferences, so they survive a restart. */
final case class KeyBindings(left: Key.Value, right: Key.Value)

object KeyBindings {
  val Default: KeyBindings = KeyBindings(Key.Left, Key.Right)

  /** Keys with a fixed meaning in the game, which can't be used for moving. */
  val Reserved: Set[Key.Value] = Set(Key.Space, Key.P, Key.Escape, Key.K, Key.M)

  private val prefs = Preferences.userRoot().node("wall-game")

  def load(): KeyBindings =
    KeyBindings(
      keyById(prefs.getInt("left", Default.left.id)).getOrElse(Default.left),
      keyById(prefs.getInt("right", Default.right.id)).getOrElse(Default.right)
    )

  def save(bindings: KeyBindings): Unit = {
    prefs.putInt("left", bindings.left.id)
    prefs.putInt("right", bindings.right.id)
  }

  private def keyById(id: Int): Option[Key.Value] = Key.values.find(_.id == id)
}
