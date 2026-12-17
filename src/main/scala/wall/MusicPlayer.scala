package wall

import javax.sound.midi.{Instrument => _, _}

import scala.util.Try

/**
 * Plays the Songs with the JDK's built-in MIDI synthesizer, each looping forever. `play` is idempotent: the
 * runtime calls it after every event with what World.music wants, and it only acts when that differs from
 * what is sounding (another song, another tempo, start or stop). If there is no MIDI support the game just
 * runs without music.
 */
final class MusicPlayer {
  import MusicPlayer._

  /** Built once: one MIDI sequence per song, in the same order as Songs.all. */
  private val sequences: Vector[Sequence] = Songs.all.map(sequenceOf)

  private val sequencer: Option[Sequencer] =
    open().fold(error => { System.err.println(s"No background music: $error"); None }, Some(_))

  def play(music: Music): Unit = sequencer.foreach(set(_, music))

  /** Stop keeps the position, so pausing and resuming carries on where the song was. A new song starts at its beginning. */
  private def set(sequencer: Sequencer, music: Music): Unit = music match {
    case Music.Silent =>
      if (sequencer.isRunning) sequencer.stop()
    case Music.Playing(song, tempo) =>
      if (!(sequencer.getSequence eq sequences(song))) switchTo(sequencer, song)
      if (sequencer.getTempoInBPM != tempo.toFloat) sequencer.setTempoInBPM(tempo.toFloat)
      if (!sequencer.isRunning) sequencer.start()
  }

  private def switchTo(sequencer: Sequencer, song: Int): Unit = {
    sequencer.stop()
    sequencer.setSequence(sequences(song))
    sequencer.setLoopStartPoint(0)
    sequencer.setLoopEndPoint(ticks(Songs.all(song).length))
    sequencer.setLoopCount(Sequencer.LOOP_CONTINUOUSLY)
    sequencer.setTickPosition(0)
  }
}

object MusicPlayer {

  /** MIDI ticks per sixteenth note. More than 1 so a note can end just before the next one starts. */
  private val TicksPerSixteenth: Int = 4

  private def open(): Try[Sequencer] = Try {
    val sequencer = MidiSystem.getSequencer() // already connected to the default (built-in) synthesizer
    sequencer.open()
    sequencer
  }

  private def sequenceOf(song: Song): Sequence = {
    val sequence = new Sequence(Sequence.PPQ, 4 * TicksPerSixteenth) // PPQ = ticks per quarter note
    val track    = sequence.createTrack()
    (song.instruments.flatMap(setUp) ++ song.notes.flatMap(noteOnOff)).foreach(track.add)
    track.add(endOfTrack(ticks(song.length)))
    sequence
  }

  /**
   * Makes the track exactly as long as the loop. Without it the track ends at the last note off, one tick
   * before the loop end, and the sequencer rejects a loop end point beyond the end of the track.
   */
  private def endOfTrack(tick: Long): MidiEvent = new MidiEvent(new MetaMessage(0x2f, Array.emptyByteArray, 0), tick)

  /** Chooses the instrument and the volume of a channel at the start of the loop. */
  private def setUp(instrument: Instrument): List[MidiEvent] =
    List(
      event(ShortMessage.PROGRAM_CHANGE, instrument.channel, instrument.program, 0, 0),
      event(ShortMessage.CONTROL_CHANGE, instrument.channel, 7, instrument.volume, 0) // controller 7 = volume
    )

  /** Note off one tick early, so no note is still sounding at the exact tick where the loop jumps back. */
  private def noteOnOff(note: Note): List[MidiEvent] =
    List(
      event(ShortMessage.NOTE_ON, note.channel, note.pitch, note.velocity, ticks(note.start)),
      event(ShortMessage.NOTE_OFF, note.channel, note.pitch, 0, ticks(note.start + note.length) - 1)
    )

  private def event(command: Int, channel: Int, data1: Int, data2: Int, tick: Long): MidiEvent =
    new MidiEvent(new ShortMessage(command, channel, data1, data2), tick)

  private def ticks(sixteenths: Int): Long = sixteenths.toLong * TicksPerSixteenth
}
