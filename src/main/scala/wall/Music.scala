package wall

/** What background music should be heard right now. World.music decides it (pure); MusicPlayer makes it heard. */
sealed trait Music
object Music {
  case object Silent extends Music

  /** `song` is an index into Songs.all. */
  final case class Playing(song: Int, tempoBpm: Int) extends Music
}

/** One note on a MIDI channel. `start` and `length` are in sixteenth notes from the start of the loop. */
final case class Note(channel: Int, pitch: Int, start: Int, length: Int, velocity: Int)

/** `program` is the General MIDI instrument number; `volume` is the channel volume (0-127). */
final case class Instrument(channel: Int, program: Int, volume: Int)

/** A song as plain data: a loop of `bars` bars in 4/4, played at `baseTempo` while the ball is slow. */
final case class Song(name: String, baseTempo: Int, bars: Int, instruments: List[Instrument], notes: List[Note]) {
  def length: Int = bars * Song.BarLength

  /** The tempo when the ball is at top speed: a quarter faster than the base tempo. */
  def maxTempo: Int = math.round(baseTempo * 1.25).toInt
}

object Song {
  val BarLength: Int = 16 // sixteenth notes in a 4/4 bar
}
