package year2024.day07

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

type Operation = (Long, Long) => Long
type Input = List[Equation]

val simpleOps: List[Operation] = List(_ + _, _ * _)
val concat: Operation = (a, b) => s"$a$b".toLong

case class Equation(res: Long, args: List[Long]):
  def check(ops: List[Operation]): Boolean =
    def rec(acc: Long, remaining: List[Long]): Boolean =
      remaining match
        case Nil => acc == res
        case arg :: tail =>
          ops.exists(op => rec(op(acc, arg), tail))

    args match
      case first :: rest => rec(first, rest)
      case Nil           => false

given Parser[List[Long]] = Parser.splitSeq[Long](" ")
given Parser[Equation] = Parser.splitAs[Equation](": ")
given Parser[Input] = Parser.lines[Equation]

object Day07 extends Year2024Day[Input](7, "Bridge Repair"):

  private val sampleInput =
    """190: 10 19
      |3267: 81 40 27
      |83: 17 5
      |156: 15 6
      |7290: 6 8 6 15
      |161011: 16 10 13
      |192: 17 8 14
      |21037: 9 7 18 13
      |292: 11 6 16 20""".stripMargin

  private def calibrationTotal(equations: Input, ops: List[Operation]): Long =
    equations.filter(_.check(ops)).sumMap(_.res)

  override def part1(equations: Input): EResult =
    calibrationTotal(equations, simpleOps).toRight

  override def part2(equations: Input): EResult =
    calibrationTotal(equations, simpleOps :+ concat).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(3749L) -> Some(11387L)
    )
  )

  override val expected: ExpectedResult =
    Some(1298103531759L) -> Some(140575048428831L)

@main def run(): Unit = Day07.runStandalone

//Year 2024 Day 07: Bridge Repair
//   === TEST: Sample ===
// [V] Part 1: 3749
// [V] Part 2: 11387
//
//=== Running on Real Data ===
//Year 2024 Day 07: Bridge Repair
//     Parse : [ 51.7ms |    3,80MB ]
// [V] Part 1: [ 23.5ms |    2,43MB ] -> 1298103531759
// [V] Part 2: [ 399.ms |   62,01MB ] -> 140575048428831
