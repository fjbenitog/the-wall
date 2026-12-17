package wall

/**
 * The game's five original songs, one per stage in turn (stage 6 plays song 1 again). Each is an 8-bar loop
 * with its own key, tempo, instruments, bass line and drum beat, written with the small helpers at the end:
 * a melody as bars of (pitch or rest, length), a bass line as chord roots plus a rhythm pattern, drums as a
 * one-bar pattern, and optional pad chords.
 */
object Songs {

  lazy val all: Vector[Song] = Vector(BrickRock, SteelShuffle, NeonNight, PixelParade, LastBrick)

  /** Index into `all` of the song for a stage: 1 -> 0, 2 -> 1, ... 6 -> 0 again. */
  def forStage(stage: Int): Int = math.floorMod(stage - 1, all.size)

  private val Lead  = 0
  private val Bass  = 1
  private val Pad   = 2
  private val Drums = 9 // channel 10 in MIDI speak: always drums

  // ---- 1. Brick Rock: A minor, square lead, synth bass, plain rock beat (the original theme) ----

  private lazy val BrickRock = Song(
    "Brick Rock",
    baseTempo = 120,
    bars = 8,
    instruments = List(Instrument(Lead, 80, 70), Instrument(Bass, 38, 85), Instrument(Drums, 0, 70)),
    notes = melody(
      List(
        List(n(E5, 2), n(A4, 2), n(C5, 2), n(E5, 2), n(D5, 2), n(C5, 2), n(B4, 2), n(C5, 2)), // Am
        List(n(A4, 4), n(F4, 2), n(A4, 2), n(C5, 4), rest(4)),                                // F
        List(n(G4, 2), n(C5, 2), n(E5, 2), n(G5, 2), n(E5, 2), n(C5, 2), n(D5, 2), n(E5, 2)), // C
        List(n(D5, 4), n(B4, 4), n(G4, 4), rest(4)),                                          // G
        List(n(A4, 2), n(C5, 2), n(E5, 2), n(A5, 2), n(G5, 2), n(E5, 2), n(C5, 2), n(E5, 2)), // Am
        List(n(F5, 4), n(E5, 2), n(D5, 2), n(C5, 4), n(A4, 4)),                               // F
        List(n(B4, 2), n(D5, 2), n(G5, 2), n(F5, 2), n(E5, 2), n(D5, 2), n(B4, 2), n(G4, 2)), // G
        List(n(A4, 6), n(E4, 2), n(A4, 8))                                                    // Am
      )
    ) ++
      bass(List(A2, F2, C3, G2, A2, F2, G2, A2), Octaves) ++
      drums(8, RockBeat)
  )

  // ---- 2. Steel Shuffle: D major, sawtooth lead, finger bass, root-fifth rock bass, busier drums ----

  private lazy val SteelShuffle = Song(
    "Steel Shuffle",
    baseTempo = 128,
    bars = 8,
    instruments = List(Instrument(Lead, 81, 62), Instrument(Bass, 33, 90), Instrument(Drums, 0, 70)),
    notes = melody(
      List(
        List(n(D5, 2), n(Fs5, 2), n(A5, 4), n(Fs5, 2), n(D5, 2), n(E5, 4)),                    // D
        List(n(Fs5, 4), n(D5, 2), n(B4, 2), n(D5, 4), rest(4)),                                // Bm
        List(n(G5, 2), n(Fs5, 2), n(E5, 2), n(D5, 2), n(B4, 4), n(D5, 4)),                     // G
        List(n(Cs5, 4), n(E5, 4), n(A5, 4), rest(4)),                                          // A
        List(n(A5, 2), n(Fs5, 2), n(D5, 2), n(Fs5, 2), n(A5, 4), rest(4)),                     // D
        List(n(B4, 2), n(D5, 2), n(Fs5, 4), n(E5, 2), n(D5, 2), n(B4, 4)),                     // Bm
        List(n(G4, 2), n(B4, 2), n(D5, 2), n(G5, 2), n(Fs5, 2), n(E5, 2), n(Cs5, 4)),          // G
        List(n(D5, 8), n(A4, 4), n(D5, 4))                                                     // D
      )
    ) ++
      bass(List(D2, B1, G2, A2, D2, B1, G2, D2), RootFifth) ++
      drums(8, DriveBeat)
  )

  // ---- 3. Neon Night: C minor, slow half-time groove, soft lead over a warm pad ----

  private lazy val NeonNight = Song(
    "Neon Night",
    baseTempo = 108,
    bars = 8,
    instruments = List(Instrument(Lead, 82, 72), Instrument(Bass, 38, 85), Instrument(Pad, 89, 55), Instrument(Drums, 0, 65)),
    notes = melody(
      List(
        List(n(G4, 4), n(C5, 4), n(Eb5, 6), n(D5, 2)),  // Cm
        List(n(C5, 8), n(Ab4, 4), rest(4)),             // Ab
        List(n(Bb4, 4), n(Eb5, 4), n(G5, 6), n(F5, 2)), // Eb
        List(n(D5, 8), n(Bb4, 4), rest(4)),             // Bb
        List(n(G5, 4), n(F5, 2), n(Eb5, 2), n(D5, 4), n(C5, 4)), // Cm
        List(n(Eb5, 4), n(C5, 4), n(Ab4, 8)),           // Ab
        List(n(F5, 4), n(D5, 4), n(Bb4, 4), n(D5, 4)),  // Bb
        List(n(C5, 12), rest(4))                        // Cm
      )
    ) ++
      bass(List(C2, Ab1, Eb2, Bb1, C2, Ab1, Bb1, C2), Syncopated) ++
      pads(List(CMinor, AbMajor, EbMajor, BbMajor, CMinor, AbMajor, BbMajor, CMinor)) ++
      drums(8, HalfTimeBeat)
  )

  // ---- 4. Pixel Parade: F major, bouncy xylophone, four-on-the-floor dance beat ----

  private lazy val PixelParade = Song(
    "Pixel Parade",
    baseTempo = 124,
    bars = 8,
    instruments = List(Instrument(Lead, 13, 85), Instrument(Bass, 38, 85), Instrument(Drums, 0, 70)),
    notes = melody(
      List(
        List(n(C5, 1), rest(1), n(A4, 1), rest(1), n(C5, 2), n(F5, 2), n(E5, 2), n(F5, 2), n(A5, 4)), // F
        List(n(G5, 2), n(E5, 2), n(C5, 2), n(E5, 2), n(G5, 4), rest(4)),                             // C
        List(n(F5, 2), n(D5, 2), n(A4, 2), n(D5, 2), n(F5, 2), n(A5, 2), n(G5, 4)),                  // Dm
        List(n(F5, 4), n(D5, 2), n(Bb4, 2), n(D5, 4), rest(4)),                                      // Bb
        List(n(A5, 2), n(G5, 2), n(F5, 2), n(C5, 2), n(A4, 2), n(C5, 2), n(F5, 4)),                  // F
        List(n(E5, 2), n(G5, 2), n(C5, 2), n(E5, 2), n(D5, 2), n(C5, 2), n(G4, 4)),                  // C
        List(n(Bb4, 2), n(D5, 2), n(F5, 2), n(D5, 2), n(C5, 4), n(E5, 4)),                           // Bb
        List(n(F5, 6), n(C5, 2), n(F5, 8))                                                           // F
      ),
      velocity = 100
    ) ++
      bass(List(F2, C2, D2, Bb1, F2, C2, Bb1, F2), RootFifth) ++
      drums(8, DanceBeat)
  )

  // ---- 5. Last Brick: E minor, fast and loud, distorted guitar lead over driving octave bass ----

  private lazy val LastBrick = Song(
    "Last Brick",
    baseTempo = 138,
    bars = 8,
    instruments = List(Instrument(Lead, 30, 60), Instrument(Bass, 34, 90), Instrument(Drums, 0, 75)),
    notes = melody(
      List(
        List(n(E5, 2), n(E5, 2), n(B4, 2), n(E5, 2), n(G5, 2), n(Fs5, 2), n(E5, 4)),                  // Em
        List(n(C5, 2), n(E5, 2), n(G5, 4), n(E5, 2), n(C5, 2), rest(4)),                              // C
        List(n(D5, 2), n(G5, 2), n(B5, 4), n(A5, 2), n(G5, 2), n(D5, 4)),                             // G
        List(n(Fs5, 4), n(A5, 4), n(Fs5, 2), n(D5, 2), rest(4)),                                      // D
        List(n(B5, 2), n(A5, 2), n(G5, 2), n(E5, 2), n(G5, 2), n(A5, 2), n(B5, 4)),                   // Em
        List(n(G5, 4), n(E5, 4), n(C5, 4), n(E5, 4)),                                                 // C
        List(n(Fs5, 2), n(D5, 2), n(A4, 2), n(D5, 2), n(Fs5, 2), n(A5, 2), n(Fs5, 2), n(D5, 2)),      // D
        List(n(E5, 8), n(B4, 4), n(E5, 4))                                                            // Em
      )
    ) ++
      bass(List(E2, C2, G2, D2, E2, C2, D2, E2), Octaves) ++
      drums(8, DriveBeat)
  )

  // ---- Pitches (MIDI note numbers, middle C = C4 = 60; s = sharp, b = flat) ----

  private val Ab1 = 32; private val Bb1 = 34; private val B1 = 35
  private val C2 = 36; private val D2 = 38; private val Eb2 = 39; private val E2 = 40; private val F2 = 41
  private val G2 = 43; private val A2 = 45; private val C3 = 48
  private val E4 = 64; private val F4 = 65; private val G4 = 67; private val Ab4 = 68; private val A4 = 69
  private val Bb4 = 70; private val B4 = 71
  private val C5 = 72; private val Cs5 = 73; private val D5 = 74; private val Eb5 = 75; private val E5 = 76
  private val F5 = 77; private val Fs5 = 78; private val G5 = 79; private val A5 = 81; private val B5 = 83

  // Pad chords, around the octave below middle C
  private val CMinor  = List(48, 51, 55) // C Eb G
  private val AbMajor = List(44, 48, 51) // Ab C Eb
  private val EbMajor = List(51, 55, 58) // Eb G Bb
  private val BbMajor = List(46, 50, 53) // Bb D F

  // ---- Bass patterns: (start in the bar, semitones above the chord root, length, velocity) ----

  private type BassHit = (Int, Int, Int, Int)

  private val Octaves: List[BassHit] =
    List.tabulate(8)(i => (i * 2, if (i % 2 == 0) 0 else 12, 2, if (i % 2 == 0) 100 else 80))

  private val RootFifth: List[BassHit] =
    List((0, 0, 3, 100), (3, 0, 1, 80), (4, 7, 2, 90), (6, 0, 2, 85), (8, 0, 3, 100), (11, 0, 1, 80), (12, 7, 2, 90), (14, 12, 2, 85))

  private val Syncopated: List[BassHit] =
    List((0, 0, 3, 100), (3, 0, 3, 85), (6, 0, 2, 80), (10, 7, 2, 85), (12, 12, 4, 90))

  // ---- Drum patterns: (General MIDI drum, positions in the bar, velocity) ----

  private type DrumPart = (Int, List[Int], Int)

  private val Kick = 36; private val Snare = 38; private val Clap = 39; private val HiHat = 42
  private val OpenHat = 46; private val Ride = 51

  private val RockBeat: List[DrumPart] =
    List((Kick, List(0, 8), 100), (Snare, List(4, 12), 90), (HiHat, List.range(0, 16, 2), 55))

  private val DriveBeat: List[DrumPart] =
    List((Kick, List(0, 6, 8, 10), 100), (Snare, List(4, 12), 95), (HiHat, List.range(0, 14, 2), 55), (OpenHat, List(14), 60))

  private val HalfTimeBeat: List[DrumPart] =
    List((Kick, List(0, 10), 95), (Snare, List(8), 85), (Ride, List.range(0, 16, 4), 50), (HiHat, List(2, 6, 10, 14), 40))

  private val DanceBeat: List[DrumPart] =
    List((Kick, List(0, 4, 8, 12), 100), (Clap, List(4, 12), 80), (OpenHat, List(2, 6, 10, 14), 55))

  // ---- Helpers that turn the descriptions above into notes ----

  private type Step = (Option[Int], Int)

  private def n(pitch: Int, length: Int): Step = (Some(pitch), length)
  private def rest(length: Int): Step         = (None, length)

  /**
   * The notes of a melody. Every bar must add up to exactly one bar: one note too short would shift every
   * later bar out of step with the bass and drums. It's fixed data, so a mistake is a programming error
   * and fails as soon as the songs load (SongsSuite loads them all).
   */
  private def melody(bars: List[List[Step]], velocity: Int = 90): List[Note] = {
    bars.zipWithIndex.foreach { case (bar, index) =>
      val length = bar.map(_._2).sum
      require(length == Song.BarLength, s"melody bar ${index + 1} lasts $length sixteenths instead of ${Song.BarLength}")
    }
    val steps  = bars.flatten
    val starts = steps.scanLeft(0)(_ + _._2)
    steps.zip(starts).collect { case ((Some(pitch), length), start) => Note(Lead, pitch, start, length, velocity) }
  }

  /** One chord root per bar, each played with the same rhythm pattern. */
  private def bass(roots: List[Int], pattern: List[BassHit]): List[Note] =
    roots.zipWithIndex.flatMap { case (root, bar) => bassBar(root, bar, pattern) }

  private def bassBar(root: Int, bar: Int, pattern: List[BassHit]): List[Note] =
    pattern.map { case (at, interval, length, velocity) => Note(Bass, root + interval, bar * Song.BarLength + at, length, velocity) }

  /** One chord per bar, held for the whole bar. */
  private def pads(chords: List[List[Int]]): List[Note] =
    chords.zipWithIndex.flatMap { case (chord, bar) => chord.map(pitch => Note(Pad, pitch, bar * Song.BarLength, Song.BarLength, 45)) }

  /** The same one-bar pattern repeated for every bar. */
  private def drums(bars: Int, pattern: List[DrumPart]): List[Note] =
    List.range(0, bars).flatMap(bar => pattern.flatMap(drumHits(bar)))

  private def drumHits(bar: Int)(part: DrumPart): List[Note] = {
    val (drum, positions, velocity) = part
    positions.map(at => Note(Drums, drum, bar * Song.BarLength + at, 1, velocity))
  }
}
