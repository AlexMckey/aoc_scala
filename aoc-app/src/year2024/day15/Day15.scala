package year2024.day15

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

import scala.collection.mutable

case class Input(maze: CharGrid, moves: Array[Char]):
  def expandedMaze: Input =
    val expanded = CharGrid.fromString(maze.map {
      case '@' => "@."
      case '.' => ".."
      case 'O' => "[]"
      case '#' => "##"
    }.mkString())
    Input(expanded, moves)

given Parser[Array[Char]] = s => Right(s.filterNot(_.isWhitespace).toCharArray)
given parser: Parser[Input] = Parser.blocksAs[Input]

object Day15 extends Year2024Day[Input](15, "Warehouse Woes"):

  private val largeSample =
    """##########
      |#..O..O.O#
      |#......O.#
      |#.OO..O.O#
      |#..O@..O.#
      |#O#..O...#
      |#O..O..O.#
      |#.OO.O.OO#
      |#....O...#
      |##########
      |
      |<vv>^<v^>v>^vv^v>v<>v^v<v<^vv<<<^><<><>>v<vvv<>^v^>^<<<><<v<<<v^vv^v>^
      |vvv<<^>^v^^><<>>><>^<<><^vv^^<>vvv<>><^^v>^>vv<>v<<<<v<^v>^<^^>>>^<v<v
      |><>vv>v^v^<>><>>>><^^>vv>v<^^^>>v^v^<^^>v^^>v^<^v>v<>>v^v^<v>v^^<^^vv<
      |<<v<^>>^^^^>>>v^<>vvv^><v<<<>^^^vv^<vvv>^>v<^^^^v<>^>vvvv><>>v^<<^^^^^
      |^><^><>>><>^^<<^^v>>><^<v>^<vv>>v>>>^v><>^v><<<<v>>v<v<v>vvv>^<><<>^><
      |^>><>^v<><^vvv<^^<><v<<<<<><^v<<<><<<^^<v<^^^><^>>^<v^><<<^>>^v<v^v<v^
      |>^>>^v>vv>^<<^v<>><<><<v<<v><>v<^vv<<<>^^v^>^^>>><<^v>>v^v><^^>>^<>vv^
      |<><^^>^^^<><vvvvv^v<v<<>^v<v>v<<^><<><<><<<^^<<<^<<>><<><^^^>^^<>^>v<>
      |^^>vv<^v^v<vv>^<><v<^v>^^^>>>^^vvv^>vvv<>>>^<^>>>>>^<<^v>^vvv<>^<><<v>
      |v^^>>><<^^<>>^v^<v^vv<>v^<<>^<^v^v><^<<<><<^<v><v<>vv>>v><v^<vv<>v^<<^""".stripMargin

  private val part2Sample =
    """#######
      |#...#.#
      |#.....#
      |#..OO@#
      |#..O..#
      |#.....#
      |#######
      |
      |<vv<<^^<<^^""".stripMargin

  private val BoxE = Pos(1, 0)
  private val BoxW = Pos(-1, 0)

  private def runSimple(maze: CharGrid, moves: Array[Char]): Long =
    val walls = maze.iterator.collect { case (p, '#') => p }.toSet
    val boxes = mutable.Set.from(maze.iterator.collect { case (p, 'O') => p })
    var robot = maze.posOf('@').get

    for move <- moves do
      val d = Dir.fromChar(move).underlying
      val target = robot + d
      if !walls(target) then
        if !boxes(target) then robot = target
        else
          val destination = Iterator.iterate(target)(_ + d).dropWhile(boxes).next()
          if !walls(destination) then
            boxes.remove(target)
            boxes.add(destination)
            robot = target

    boxes.iterator.map(p => p.y.toLong * 100 + p.x).sum

  private def runExtended(maze: CharGrid, moves: Array[Char]): Long =
    val walls = maze.iterator.collect { case (p, '#') => p }.toSet
    val boxes = mutable.Set.from(maze.iterator.collect { case (p, '[') => p })
    var robot = maze.posOf('@').get

    for move <- moves do
      val d = Dir.fromChar(move).underlying
      val affected = mutable.Set.empty[Pos]
      val queue = mutable.ArrayDeque(robot + d)
      var blocked = false

      while queue.nonEmpty && !blocked do
        val p = queue.removeHead()
        if walls(p) then blocked = true
        else
          val left = if boxes(p) then Some(p) else Option.when(boxes(p + BoxW))(p + BoxW)
          left.filter(affected.add).foreach: box =>
            queue.append(box + d)
            queue.append(box + BoxE + d)

      if !blocked then
        boxes.subtractAll(affected)
        boxes.addAll(affected.map(_ + d))
        robot += d

    boxes.iterator.map(p => p.y.toLong * 100 + p.x).sum

  override def part1(i: Input): EResult = runSimple(i.maze, i.moves).toRight
  override def part2(i: Input): EResult = runExtended(i.expandedMaze.maze, i.moves).toRight

  override val tests: List[TestCase] = List(
    TestCase("Sample", largeSample, Some(10092L) -> Some(9021L)),
    TestCase("Part2 sample", part2Sample, None -> Some(618L))
  )

  override val expected: ExpectedResult = Some(1516281L) -> Some(1527969L)

@main def run(): Unit = Day15.runStandalone

// Year 2024 Day 15: Warehouse Woes
//   === TEST: Sample ===
// [V] Part 1: 10092
// [V] Part 2: 9021
//   === TEST: Part2 sample ===
// [?] Part 1: 908
// [V] Part 2: 618
//
// === Running on Real Data ===
// Year 2024 Day 15: Warehouse Woes
//      Parse : [ 9.05ms | 584,87KB ]
// [V] Part 1: [ 63.3ms | 2,22MB ] -> 1516281
// [V] Part 2: [ 268.ms | 2,56MB ] -> 1527969
