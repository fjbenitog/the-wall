package wall

import scala.annotation.tailrec
import scala.util.Random

/**
 * Stage layouts as text maps: one string per row, one character per column.
 *   '#' normal brick, '2' / '3' needs 2 / 3 hits, 'X' unbreakable, '.' empty.
 * Stages 1-3 are hand made. From stage 4 on they are generated from the stage number, so the same stage
 * always has the same layout, and they get harder (more tough and unbreakable bricks, more rows) as it grows.
 */
object Stage {

  def layout(stage: Int): Vector[Brick] = parse(map(stage))

  /** How many of each power-up a stage hides: (power-up, at least, at most). */
  val Bonuses: List[(PowerUp, Int, Int)] =
    List((PowerUp.Laser, 0, 1), (PowerUp.Sticky, 1, 2), (PowerUp.MultiBall, 1, 1), (PowerUp.Wide, 1, 2))

  /**
   * Hides the stage's power-ups (how many of each: Bonuses) in random breakable bricks. Seeded by the stage
   * like the layout, so the game logic stays pure: the same stage always hides the same power-ups in the
   * same bricks.
   */
  def withBonuses(stage: Int, bricks: Vector[Brick]): Vector[Brick] = {
    val random   = new Random(stage.toLong * 104729 + 1)
    val powerUps = Bonuses.flatMap { case (powerUp, min, max) => List.fill(min + random.nextInt(max - min + 1))(powerUp) }
    val places   = random.shuffle(bricks.indices.filterNot(bricks(_).isUnbreakable).toList)
    places.zip(powerUps).foldLeft(bricks)(hide)
  }

  private def hide(bricks: Vector[Brick], place: (Int, PowerUp)): Vector[Brick] = {
    val (index, powerUp) = place
    bricks.updated(index, bricks(index).copy(bonus = Some(powerUp)))
  }

  def map(stage: Int): List[String] = stage match {
    case 1 => Classic
    case 2 => Steel
    case 3 => Reinforced
    case n => generated(n)
  }

  def parse(rows: List[String]): Vector[Brick] =
    rows.zipWithIndex.flatMap { case (line, row) => rowBricks(line, row) }.toVector

  private def rowBricks(line: String, row: Int): List[Brick] =
    line.toList.zipWithIndex.flatMap { case (cell, column) => strengthOf(cell).map(Brick.at(row, column, _)) }

  private def strengthOf(cell: Char): Option[Strength] = cell match {
    case '#'                       => Some(Strength.Normal)
    case 'X'                       => Some(Strength.Unbreakable)
    case d if d >= '2' && d <= '9' => Some(Strength.tough(d.asDigit))
    case _                         => None
  }

  // ---- Hand made stages ----

  private val Classic: List[String] = List.fill(Brick.Rows)("#" * Brick.Columns)

  private val Steel: List[String] = List(
    "##########",
    "X########X",
    "##########",
    "###XXXX###",
    "##########",
    "##########"
  )

  private val Reinforced: List[String] = List(
    "3333333333",
    "##########",
    "#33####33#",
    "##########",
    "##########",
    "##########"
  )

  // ---- Generated stages ----

  private val MinBreakable: Int    = 20
  private val MaxSteelPerHalf: Int = 2

  /** 0.0 at stage 4, growing to 1.0 at stage 16 and staying there. */
  private def difficulty(stage: Int): Double = math.min(1.0, (stage - 4) / 12.0)

  private def generated(stage: Int): List[String] = {
    val random = new Random(stage.toLong * 7919) // seeded: same stage, same layout
    generate(random, difficulty(stage))
  }

  /** Keeps drawing layouts until one is playable: enough breakable bricks, and none walled in by steel. */
  @tailrec
  private def generate(random: Random, difficulty: Double): List[String] = {
    val rows = List.fill(6 + math.round(difficulty * 2).toInt)(row(random, difficulty))
    if (playable(rows)) rows else generate(random, difficulty)
  }

  /** Left half drawn at random, right half its mirror image: generated walls look designed, not noisy. */
  @tailrec
  private def row(random: Random, difficulty: Double): String = {
    val half = List.fill(Brick.Columns / 2)(cell(random.nextDouble(), difficulty)).mkString
    if (half.count(_ == 'X') <= MaxSteelPerHalf) half + half.reverse else row(random, difficulty)
  }

  private def cell(roll: Double, difficulty: Double): Char =
    pick(
      roll,
      List(
        '.' -> 0.10,
        'X' -> (0.04 + 0.08 * difficulty),
        '3' -> (0.05 + 0.15 * difficulty),
        '2' -> (0.10 + 0.10 * difficulty)
      )
    )

  /** Each cell gets its share of [0, 1); whatever is left over is a normal brick. */
  private def pick(roll: Double, weights: List[(Char, Double)]): Char = {
    val upTo = weights.scanLeft(0.0)(_ + _._2).tail
    weights.zip(upTo).collectFirst { case ((cell, _), limit) if roll < limit => cell }.getOrElse('#')
  }

  private def playable(rows: List[String]): Boolean = {
    val bricks = parse(rows)
    bricks.count(!_.isUnbreakable) >= MinBreakable && allReachable(rows)
  }

  // ---- Reachability: can the ball get to every breakable brick? ----

  private type Cell = (Int, Int) // (row, column)

  /**
   * Flood fill from the open space above and below the wall through every cell that isn't steel (empty
   * cells, and breakable bricks once broken). A breakable brick it can't reach is walled in for good.
   */
  private def allReachable(rows: List[String]): Boolean = {
    val grid    = rows.toVector
    val edges   = cells(grid).filter { case (row, _) => row == 0 || row == grid.size - 1 }
    val starts  = edges.filter(passable(grid, _))
    val reached = flood(grid, starts.toSet, starts)
    cells(grid).filter(isBreakable(grid, _)).forall(reached)
  }

  @tailrec
  private def flood(grid: Vector[String], seen: Set[Cell], frontier: List[Cell]): Set[Cell] = frontier match {
    case Nil => seen
    case cell :: rest =>
      val next = neighbours(cell).filter(passable(grid, _)).filterNot(seen)
      flood(grid, seen ++ next, next ++ rest)
  }

  private def cells(grid: Vector[String]): List[Cell] =
    for {
      row    <- grid.indices.toList
      column <- grid(row).indices.toList
    } yield (row, column)

  private def neighbours(cell: Cell): List[Cell] = {
    val (row, column) = cell
    List((row - 1, column), (row + 1, column), (row, column - 1), (row, column + 1))
  }

  private def passable(grid: Vector[String], cell: Cell): Boolean = {
    val (row, column) = cell
    grid.indices.contains(row) && grid(row).indices.contains(column) && grid(row)(column) != 'X'
  }

  private def isBreakable(grid: Vector[String], cell: Cell): Boolean = {
    val (row, column) = cell
    strengthOf(grid(row)(column)).exists(_ != Strength.Unbreakable)
  }
}
