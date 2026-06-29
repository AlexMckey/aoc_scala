package year2019.day03

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day

import scala.util.matching.Regex

type Move = (Dir, Int)
type Wire = List[Move]
type Input = (Wire, Wire)

private val SegmentPattern: Regex = """([UDLR])(\d+)""".r

given Parser[Move] = Parser.matchedAs[Move](SegmentPattern)
given Parser[Wire] = Parser.splitSeq[Move](",")
given Parser[Input] = Parser.linesAs[Input]

object Day03 extends Year2019Day[Input](3, "Crossed Wires"):

  private def visitedSteps(wire: Wire): Map[Pos, Int] =
    Pos
      .walk(Pos.Zero, wire)
      .zipWithIndex
      .foldLeft(Map.empty[Pos, Int]):
        case (steps, (pos, zeroBasedStep)) =>
          steps.updatedWith(pos)(_.orElse(Some(zeroBasedStep + 1)))

  private def intersections(wires: Input): Map[Pos, Int] =
    val firstWire = visitedSteps(wires._1)
    val secondWire = visitedSteps(wires._2)
    firstWire.keySet.intersect(secondWire.keySet).map: pos =>
      pos -> (firstWire(pos) + secondWire(pos))
    .toMap

  override def part1(wires: Input): EResult =
    intersections(wires).keys
      .map(_.manhattanDistance(Pos.Zero))
      .minOption
      .toRight(AOCError.RuntimeError("Wires do not cross"))

  override def part2(wires: Input): EResult =
    intersections(wires).values
      .minOption
      .toRight(AOCError.RuntimeError("Wires do not cross"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample 1",
      """R8,U5,L5,D3
        |U7,R6,D4,L4""".stripMargin,
      Some(6) -> Some(30)
    ),
    TestCase(
      "Official sample 2",
      """R75,D30,R83,U83,L12,D49,R71,U7,L72
        |U62,R66,U55,R34,D71,R55,D58,R83""".stripMargin,
      Some(159) -> Some(610)
    ),
    TestCase(
      "Official sample 3",
      """R98,U47,R26,D63,R33,U87,L62,D20,R33,U53,R51
        |U98,R91,D20,R16,D67,R40,U7,R15,U6,R7""".stripMargin,
      Some(135) -> Some(410)
    ),
  )

  override val expected: ExpectedResult =
    Some(1064) -> Some(25676)

@main def run(): Unit = Day03.runStandalone

//Year 2019 Day 03: Crossed Wires
//   === TEST: Official sample 1 ===
// [V] Part 1: 6
// [V] Part 2: 30
//   === TEST: Official sample 2 ===
// [V] Part 1: 159
// [V] Part 2: 610
//   === TEST: Official sample 3 ===
// [V] Part 1: 135
// [V] Part 2: 410
//
//=== Running on Real Data ===
//Year 2019 Day 03: Crossed Wires
//     Parse : [ 19.2ms |    1,34MB ]
// [V] Part 1: [ 273.ms |   32,30MB ] -> 1064
// [V] Part 2: [ 185.ms |   31,75MB ] -> 25676
