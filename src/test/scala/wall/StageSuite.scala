package wall

class StageSuite extends munit.FunSuite {

  private val generated = 4 to 200

  test("stage 1 is the classic wall: 6 full rows of normal bricks") {
    val bricks = Stage.layout(1)
    assertEquals(bricks.size, Brick.Rows * Brick.Columns)
    assert(bricks.forall(_.strength == Strength.Normal))
  }

  test("stage 2 has unbreakable bricks, stage 3 has bricks needing 3 hits") {
    assert(Stage.layout(2).exists(_.isUnbreakable))
    assert(Stage.layout(3).exists(_.strength == Strength.Hits(3, 3)))
  }

  test("parse reads every kind of cell") {
    val bricks = Stage.parse(List("#.X2", "3..."))
    assertEquals(bricks.map(_.strength), Vector(Strength.Normal, Strength.Unbreakable, Strength.tough(2), Strength.tough(3)))
    assertEquals(bricks.map(_.row), Vector(0, 0, 0, 1))
    assertEquals(bricks(1), Brick.at(0, 2, Strength.Unbreakable))
  }

  test("generated stages are the same every time for the same stage number") {
    generated.foreach(stage => assertEquals(Stage.map(stage), Stage.map(stage)))
  }

  test("generated stages differ from each other") {
    assert(generated.map(Stage.map).distinct.size > generated.size * 9 / 10)
  }

  test("generated stages fit the board, are mirrored and have at least 20 breakable bricks") {
    generated.foreach { stage =>
      val rows = Stage.map(stage)
      assert(rows.size >= 6 && rows.size <= 8, s"stage $stage: ${rows.size} rows")
      assert(rows.forall(row => row.length == Brick.Columns && row == row.reverse), s"stage $stage: $rows")
      assert(Stage.layout(stage).count(!_.isUnbreakable) >= 20, s"stage $stage")
    }
  }

  test("later stages are harder: more tough and unbreakable bricks") {
    def hard(stages: Range): Int = stages.map(s => Stage.layout(s).count(b => b.strength != Strength.Normal)).sum
    assert(hard(30 to 49) > hard(4 to 23))
  }

  test("generated stages never wall in a breakable brick with steel") {
    // A breakable brick whose four neighbours are all steel (or the side walls) could never be reached.
    generated.foreach { stage =>
      val grid = Stage.map(stage).toVector
      for {
        row    <- grid.indices
        column <- grid(row).indices
        if grid(row)(column) != 'X' && grid(row)(column) != '.'
      } {
        val around = List((row - 1, column), (row + 1, column), (row, column - 1), (row, column + 1))
        val open = around.exists { case (r, c) =>
          r < 0 || r >= grid.size || (grid(r).indices.contains(c) && grid(r)(c) != 'X')
        }
        assert(open, s"stage $stage: brick at ($row, $column) is walled in:\n${grid.mkString("\n")}")
      }
    }
  }
}
