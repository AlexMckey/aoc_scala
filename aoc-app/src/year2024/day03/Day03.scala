package year2024.day03

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumCollect
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

enum Instruction:
  case Mul(x: Int, y: Int)
  case Enable
  case Disable

object Instruction:
  def parse(s: String): Instruction =
    s match
      case s"mul($x,$y)" => Mul(x.toInt, y.toInt)
      case "do()" => Enable
      case "don't()" => Disable

type Input = List[Instruction]

private val instructionRegex = """mul\(\d{1,3},\d{1,3}\)|do\(\)|don't\(\)""".r

given parser: Parser[Input] =
  Parser.matchedSeq[String](instructionRegex).map(_.map(Instruction.parse))

object Day03 extends Year2024Day[Input](3, "Mull It Over"):

  private def enabledSum(instructions: Input): Int =
    instructions.foldLeft(0 -> true):
      case ((sum, enabled), Instruction.Mul(x, y)) =>
        val nextSum = if enabled then sum + x * y else sum
        nextSum -> enabled
      case ((sum, _), Instruction.Enable) => sum -> true
      case ((sum, _), Instruction.Disable) => sum -> false
    ._1

  override def part1(instructions: Input): EResult =
    instructions.sumCollect:
      case Instruction.Mul(x, y) => x * y
    .toRight

  override def part2(instructions: Input): EResult =
    enabledSum(instructions).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      "xmul(2,4)%&mul[3,7]!@^do_not_mul(5,5)+mul(32,64]then(mul(11,8)mul(8,5))",
      Some(161) -> Some(161)
    ),
    TestCase(
      "Sample with switches",
      "xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))",
      Some(161) -> Some(48)
    )
  )

  override val expected: ExpectedResult = Some(170778545) -> Some(82868252)

@main def run(): Unit = Day03.runStandalone

//Year 2024 Day 03: Mull It Over
//   === TEST: Sample ===
// [V] Part 1: 161
// [V] Part 2: 161
//   === TEST: Sample with switches ===
// [V] Part 1: 161
// [V] Part 2: 48
//
//=== Running on Real Data ===
//Year 2024 Day 03: Mull It Over
//     Parse : [ 37.9ms |    1,28MB ]
// [V] Part 1: [ 2.12ms |  220,87KB ] -> 170778545
// [V] Part 2: [ 1.15ms |   73,63KB ] -> 82868252
