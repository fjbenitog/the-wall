package wall

class SongsSuite extends munit.FunSuite {

  test("there are five songs, all different (loading them also checks every melody bar is one bar long)") {
    assertEquals(Songs.all.size, 5)
    assertEquals(Songs.all.map(_.name).distinct.size, 5)
    assertEquals(Songs.all.map(_.notes).distinct.size, 5)
  }

  Songs.all.foreach { song =>
    test(s"${song.name}: every note fits inside the loop") {
      song.notes.foreach(note => assert(note.start >= 0 && note.length > 0 && note.start + note.length <= song.length, note))
    }

    test(s"${song.name}: the melody ends in the last bar") {
      val lead = song.notes.filter(_.channel == 0)
      assert(lead.map(n => n.start + n.length).max > song.length - Song.BarLength)
    }

    test(s"${song.name}: every note uses a channel that has an instrument") {
      val channels = song.instruments.map(_.channel).toSet
      assert(song.notes.forall(note => channels.contains(note.channel)))
    }

    test(s"${song.name}: pitches, velocities, programs and volumes are valid MIDI values") {
      assert(song.notes.forall(n => (0 to 127).contains(n.pitch) && (1 to 127).contains(n.velocity)))
      assert(song.instruments.forall(i => (0 to 127).contains(i.program) && (0 to 127).contains(i.volume)))
    }
  }

  test("stages take the songs in turn") {
    assertEquals((1 to 11).map(Songs.forStage), Vector(0, 1, 2, 3, 4, 0, 1, 2, 3, 4, 0))
  }
}
