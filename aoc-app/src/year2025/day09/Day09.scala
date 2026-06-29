package year2025.day09

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.collection.findMapOpt
import mckey_lib.geometry.grid.{Box, Pos}
import mckey_lib.parser.Parser
import year2025.Year2025Day

type Input = List[Pos]

given Parser[Input] = Parser.nonEmptyLines[Pos]

object Day09 extends Year2025Day[Input](9, "Movie Theater"):

  private case class Rect(a: Pos, b: Pos):
    private val min = a min b
    private val max = a max b

    def area: Long = Box.normalized(a, b).area

    def intersects(other: Rect): Boolean =
      min.x < other.max.x &&
        max.x > other.min.x &&
        min.y < other.max.y &&
        max.y > other.min.y

  private def rectangles(points: List[Pos]): Iterator[Rect] =
    points.combinations(2).collect:
      case List(a, b) => Rect(a, b)

  def largestSeatArea(corners: List[Pos]): Option[Long] =
    rectangles(corners).map(_.area).maxOption

  def largestInternalSeatArea(corners: List[Pos]): Option[Long] =
    if corners.size < 2 then None
    else
      val closed = corners :+ corners.head
      val edges = closed.zip(closed.tail).map(Rect.apply).toVector

      rectangles(corners)
        .toVector
        .sortBy(rect => -rect.area)
        .findMapOpt: rect =>
          Option.when(!edges.exists(_.intersects(rect)))(rect.area)

  override def part1(corners: Input): EResult =
    largestSeatArea(corners).toRight(AOCError.RuntimeError("Need at least two corners"))

  override def part2(corners: Input): EResult =
    largestInternalSeatArea(corners).toRight(AOCError.RuntimeError("No non-intersecting rectangle found"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """7,1
        |11,1
        |11,7
        |9,7
        |9,5
        |2,5
        |2,3
        |7,3""".stripMargin,
      Some(50) -> Some(24)
    )
  )

  override val expected: ExpectedResult =
    Some(4781377701L) -> Some(1470616992)

@main def run(): Unit = Day09.runStandalone

//Year 2025 Day 09: Movie Theater
//   === TEST: Official sample ===
// [V] Part 1: 50
// [V] Part 2: 24
//
//=== Running on Real Data ===
//Year 2025 Day 09: Movie Theater
//     Parse : [ 19.6ms |  940,53KB ]
// [V] Part 1: [ 371.ms |   42,03MB ] -> 4781377701
// [V] Part 2: [ 538.ms |   16,76MB ] -> 1470616992
