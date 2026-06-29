package year2019.day09

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day
import year2019.intcode.{IntcodeComputer, Program}

given Parser[Program] = Parser.longs.map(_.toVector)

object Day09 extends Year2019Day[Program](9, "Sensor Boost"):

  private def boostCode(program: Program, input: Long): Long =
    val computer = IntcodeComputer(program)
    computer.run(List(input))
    computer.drainOutput().last

  override def part1(program: Program): EResult =
    boostCode(program, 1L).toRight

  override def part2(program: Program): EResult =
    boostCode(program, 2L).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Large multiplication output",
      "1102,34915192,34915192,7,4,7,99,0",
      Some(1219070632396864L) -> Some(1219070632396864L)
    ),
    TestCase(
      "Large immediate output",
      "104,1125899906842624,99",
      Some(1125899906842624L) -> Some(1125899906842624L)
    ),
    TestCase(
      "Relative mode input and output",
      "109,3,203,0,204,0,99",
      Some(1L) -> Some(2L)
    )
  )

  override val expected: ExpectedResult =
    Some(2427443564L) -> Some(87221L)

@main def run(): Unit = Day09.runStandalone

//Year 2019 Day 09: Sensor Boost
//   === TEST: Large multiplication output ===
// [V] Part 1: 1219070632396864
// [V] Part 2: 1219070632396864
//   === TEST: Large immediate output ===
// [V] Part 1: 1125899906842624
// [V] Part 2: 1125899906842624
//   === TEST: Relative mode input and output ===
// [V] Part 1: 1
// [V] Part 2: 2
//
//=== Running on Real Data ===
//Year 2019 Day 09: Sensor Boost
//     Parse : [ 11.5ms |  746,09KB ]
// [V] Part 1: [ 5.48ms |  447,66KB ] -> 2427443564
// [V] Part 2: [ 65.5ms |   18,79MB ] -> 87221
