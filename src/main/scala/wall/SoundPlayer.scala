package wall

import javax.sound.sampled._

import scala.util.Try

/**
 * Retro beeps made on the fly: square waves written straight into a byte buffer and played with
 * javax.sound.sampled. No audio files. If there is no audio device the game just runs silent.
 */
final class SoundPlayer {
  import SoundPlayer._

  private val clips: Map[Sfx, Clip] =
    Sfx.all.flatMap(sfx => createClip(render(melody(sfx))).toOption.map(sfx -> _)).toMap

  def play(sfx: Sfx): Unit =
    clips.get(sfx).foreach { clip =>
      clip.stop()
      clip.setFramePosition(0)
      clip.start()
    }
}

object SoundPlayer {

  /** A tone that slides from `fromHz` to `toHz` (the same value for a flat note). */
  private final case class Note(fromHz: Double, toHz: Double, millis: Int)

  private val SampleRate: Float = 22050f
  private val Volume: Double    = 0.2
  private val Format            = new AudioFormat(SampleRate, 8, 1, true, false)

  private def flat(hz: Double, millis: Int): Note = Note(hz, hz, millis)

  private def melody(sfx: Sfx): List[Note] = sfx match {
    case Sfx.Launch    => List(Note(400, 800, 80))
    case Sfx.WallHit   => List(flat(520, 25))
    case Sfx.PaddleHit => List(flat(300, 50))
    case Sfx.BrickHit  => List(Note(800, 1000, 45))
    case Sfx.Crack     => List(flat(1400, 15), Note(320, 180, 45))
    case Sfx.Clank     => List(flat(1800, 20), flat(1250, 70))
    case Sfx.LifeLost  => List(Note(600, 120, 450))
    case Sfx.Respawn   => List(Note(300, 900, 90), flat(900, 60))
    case Sfx.GameOver  => List(flat(400, 200), flat(300, 200), flat(200, 200), Note(150, 80, 600))
    case Sfx.Win       => List(flat(523, 120), flat(659, 120), flat(784, 120), flat(1047, 400))
    case Sfx.PowerUp   => List(flat(660, 50), flat(880, 50), flat(1320, 110))
    case Sfx.Laser     => List(Note(1600, 500, 90))
  }

  private def render(notes: List[Note]): Array[Byte] = notes.toArray.flatMap(renderNote)

  private def renderNote(note: Note): Array[Byte] = {
    val samples  = (SampleRate * note.millis / 1000).toInt
    val duration = note.millis / 1000.0
    val attack   = SampleRate * 0.002 // 2 ms fade in and 30% fade out: no clicks
    val release  = samples * 0.3
    Array.tabulate(samples) { i =>
      val t = i / SampleRate.toDouble
      // Integral of a linear frequency slide gives the phase (in cycles)
      val phase    = note.fromHz * t + (note.toHz - note.fromHz) * t * t / (2 * duration)
      val square   = if (phase % 1.0 < 0.5) 1.0 else -1.0
      val envelope = math.min(1.0, i / attack) * math.min(1.0, (samples - i) / release)
      (square * envelope * Volume * 127).toByte
    }
  }

  private def createClip(data: Array[Byte]): Try[Clip] = Try {
    val clip = AudioSystem.getClip()
    clip.open(Format, data, 0, data.length)
    clip
  }
}
