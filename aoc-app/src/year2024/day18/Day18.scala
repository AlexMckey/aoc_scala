package year2024.day18

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Box, Pos}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.search.BinarySearch.binarySearch
import mckey_lib.traverse.BFS
import year2024.Year2024Day

final case class Memory(bytes: List[Pos]):
  private val end = Pos(bytes.iterator.map(_.x).max, bytes.iterator.map(_.y).max)
  private val box = Box(Pos.Zero, end)
  private val initialBytes = if end == Pos(6, 6) then 12 else 1024

  private def distanceAfter(count: Int): Option[Int] =
    val blocked = bytes.iterator.take(count).toSet
    val neighbors = (pos: Pos) => pos.nearAxis.filter(box.contains).filterNot(blocked)
    BFS(Pos.Zero, neighbors).search(end).map:
      case (_, distance) => distance

  def shortestPath: Option[Int] = distanceAfter(initialBytes)

  def firstBlockingByte: Option[Pos] =
    Option.when(distanceAfter(0).nonEmpty && distanceAfter(bytes.length).isEmpty):
      val (count, _) = binarySearch(0, bytes.length)(identity)(distanceAfter(_).isEmpty)
      count
    .filter(_ > 0)
    .map(count => bytes(count - 1))

type Input = Memory

given Parser[Input] = Parser.lines[Pos].map(Memory.apply)

object Day18 extends Year2024Day[Input](18, "RAM Run"):
  private val sample =
    """5,4
      |4,2
      |4,5
      |3,0
      |2,1
      |6,3
      |2,4
      |1,5
      |0,6
      |3,3
      |2,6
      |5,1
      |1,2
      |5,5
      |2,5
      |6,5
      |1,4
      |0,4
      |6,4
      |1,1
      |6,1
      |1,0
      |0,5
      |1,6
      |2,0""".stripMargin

  override def part1(memory: Input): EResult =
    memory.shortestPath.toRight(AOCError.Unsolved("No path to the exit"))

  override def part2(memory: Input): EResult =
    memory.firstBlockingByte
      .map(pos => s"${pos.x},${pos.y}")
      .toRight(AOCError.Unsolved("No blocking byte found"))

  override val tests: List[TestCase] = List(
    TestCase("Official sample", sample, Some(22) -> Some("6,1"))
  )

  override val expected: ExpectedResult = Some(326) -> Some("18,62")

@main def run(): Unit = Day18.runStandalone

//Year 2024 Day 18: RAM Run
//   === TEST: Official sample ===
// [V] Part 1: 22
// [V] Part 2: 6,1
//
//=== Running on Real Data ===
//Year 2024 Day 18: RAM Run
//     Parse : [ 53.6ms | 3,82MB ]
// [V] Part 1: [ 34.5ms | 1,86MB ] -> 326
// [V] Part 2: [ 75.3ms | 3,55MB ] -> 18,62
