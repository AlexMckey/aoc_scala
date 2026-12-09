package year2026.day09deduce

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.traverse.BFS
import year2026.Year2026Day
import Dir.asGridDir

import scala.annotation.tailrec

/** Fill blank cells by rewriting the character grid.
  *
  * A blank becomes a pipe when it already has two links, or when the links it
  * has plus the blanks around it are exactly two. Part 2 refuses a blank that
  * would join two pipes of the same region while another region is still open.
  */
object Day09 extends Year2026Day[Rest](9, "Peaceful Parlor", "deduce"):

  private val traces: Map[Char, (Long, Set[Dir])] = Map(
    '|' -> (2L, "UD"),
    '-' -> (3L, "LR"),
    'F' -> (5L, "DR"),
    '7' -> (7L, "DL"),
    'L' -> (11L, "UR"),
    'J' -> (13L, "UL"),
  ).map:
    case (ch, (cost, letters)) => ch -> (cost, letters.map(_.asGridDir).toSet)

  private val pipeOf: Map[Set[Dir], Char] = traces.map:
    case (ch, (_, dirs)) => dirs -> ch

  private def links(grid: CharGrid, loc: Pos): Vector[Pos] =
    loc.nearAxis.filter: neighbor =>
      grid.get(neighbor).exists: ch =>
        traces.get(ch).exists((_, dirs) => dirs.exists(dir => neighbor + dir == loc))

  private def blanks(grid: CharGrid, loc: Pos): Vector[Pos] =
    loc.nearAxis.filter(neighbor => grid.get(neighbor).contains('.'))

  private def deduce(grid: CharGrid, loc: Pos, forbidden: Pos => Boolean): Char =
    val connected = links(grid, loc)
    val open = blanks(grid, loc).filterNot(forbidden)
    val chosen = if connected.size == 2 then connected else connected ++ open
    if chosen.size == 2 then pipeOf(chosen.map(neighbor => Dir.between(loc, neighbor)).toSet)
    else '.'

  private def regions(grid: CharGrid): List[Set[Pos]] =
    val pipes = grid.iterator.collect { case (pos, ch) if ch != '.' && ch != '#' => pos }.toSet
    BFS.components(pipes)(links(grid, _))

  private def sweep(grid: CharGrid, singleLoop: Boolean): CharGrid =
    val parts = if singleLoop then regions(grid) else Nil
    grid.mapPos: (loc, ch) =>
      if ch != '.' then ch
      else
        val forbidden: Pos => Boolean =
          if !singleLoop then _ => false
          else
            blank =>
              parts.sizeIs > 1 &&
                links(grid, loc).exists(a => links(grid, blank).exists(b => parts.exists(part => part(a) && part(b))))
        deduce(grid, loc, forbidden)

  @tailrec
  private def settle(grid: CharGrid, singleLoop: Boolean): CharGrid =
    val next = sweep(grid, singleLoop)
    if next == grid then grid else settle(next, singleLoop)

  private def totalCost(grid: CharGrid): Long =
    grid.iterator.foldLeft(0L):
      case (sum, (loc, ch)) =>
        traces.get(ch) match
          case Some((cost, _)) => sum + cost * (1 + loc.y + 1000 * loc.x)
          case None            => sum

  private def printTime(input: String, singleLoop: Boolean): Long =
    totalCost(settle(CharGrid.fromString(input), singleLoop))

  override def part1(input: String): EResult =
    printTime(input, singleLoop = false).toRight

  override def part2(input: String): EResult =
    printTime(input, singleLoop = true).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "...#..\n......\nF...F.\nL..7..\n......\n...#..",
      Some(290521) -> Some(662985),
    ),
    TestCase(
      "Test2", "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n..........",
      Some(1853455) -> Some(2663193),
    ),
  )

  override val expected: ExpectedResult = Some(7968858132L) -> Some(8735546897L)

@main def run(): Unit = Day09.runStandalone

//Year 2026 Day 09 deduce: Peaceful Parlor
//   === TEST: Test1 ===
// [V] Part 1: 290521
// [V] Part 2: 662985
//   === TEST: Test2 ===
// [V] Part 1: 1853455
// [V] Part 2: 2663193
//
//=== Running on Real Data ===
//Year 2026 Day 09 deduce: Peaceful Parlor
//     Parse : [ 0.06ms |  627,53KB ]
// [V] Part 1: [ 305.ms |   23,10MB ] -> 7968858132
// [V] Part 2: [  6.56s |   67,55MB ] -> 8735546897
