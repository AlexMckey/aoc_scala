package year2019.day05

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day
import year2019.intcode.{IntcodeComputer, Program}

type Input = Program

given Parser[Input] = Parser.longs.map(_.toVector)

object Day05 extends Year2019Day[Input](5, "Sunny with a Chance of Asteroids"):

  private def diagnosticCode(program: Input, input: Long): EResult =
    val computer = IntcodeComputer(program)
    computer.run(List(input))
    computer.drainOutput().last.toRight

  override def part1(program: Input): EResult =
    diagnosticCode(program, 1L)

  override def part2(program: Input): EResult =
    diagnosticCode(program, 5L)

  override val tests: List[TestCase] = List(
    TestCase("Echo input", "3,0,4,0,99", Some(1L) -> Some(5L)),
    TestCase("Position mode equals 8", "3,9,8,9,10,9,4,9,99,-1,8", Some(0L) -> Some(0L)),
    TestCase("Position mode equals part inputs", "3,9,8,9,10,9,4,9,99,-1,1", Some(1L) -> Some(0L)),
    TestCase("Position mode less than 8", "3,9,7,9,10,9,4,9,99,-1,8", Some(1L) -> Some(1L)),
    TestCase("Immediate mode equals 8", "3,3,1108,-1,8,3,4,3,99", Some(0L) -> Some(0L)),
    TestCase("Immediate mode less than 8", "3,3,1107,-1,8,3,4,3,99", Some(1L) -> Some(1L)),
    TestCase("Position mode jump", "3,12,6,12,15,1,13,14,13,4,13,99,-1,0,1,9", Some(1L) -> Some(1L)),
    TestCase("Immediate mode jump", "3,3,1105,-1,9,1101,0,0,12,4,12,99,1", Some(1L) -> Some(1L)),
    TestCase(
      "Larger example below 8",
      "3,21,1008,21,8,20,1005,20,22,107,8,21,20,1006,20,31,1106,0,36,98,0,0,1002,21,125,20,4,20,1105,1,46,104,999,1105,1,46,1101,1000,1,20,4,20,1105,1,46,98,99",
      Some(999L) -> Some(999L)
    )
  )

  override val expected: ExpectedResult =
    Some(7259358L) -> Some(11826654L)

@main def run(): Unit = Day05.runStandalone

//Year 2019 Day 05: Sunny with a Chance of Asteroids
//   === TEST: Echo input ===
// [V] Part 1: 1
// [V] Part 2: 5
//   === TEST: Position mode equals 8 ===
// [V] Part 1: 0
// [V] Part 2: 0
//   === TEST: Position mode equals part inputs ===
// [V] Part 1: 1
// [V] Part 2: 0
//   === TEST: Position mode less than 8 ===
// [V] Part 1: 1
// [V] Part 2: 1
//   === TEST: Immediate mode equals 8 ===
// [V] Part 1: 0
// [V] Part 2: 0
//   === TEST: Immediate mode less than 8 ===
// [V] Part 1: 1
// [V] Part 2: 1
//   === TEST: Position mode jump ===
// [V] Part 1: 1
// [V] Part 2: 1
//   === TEST: Immediate mode jump ===
// [V] Part 1: 1
// [V] Part 2: 1
//   === TEST: Larger example below 8 ===
// [V] Part 1: 999
// [V] Part 2: 999
//
//=== Running on Real Data ===
//Year 2019 Day 05: Sunny with a Chance of Asteroids
//     Parse : [ 7.53ms |  372,42KB ]
// [V] Part 1: [ 3.05ms |  223,45KB ] -> 7259358
// [V] Part 2: [ 2.57ms |  149,00KB ] -> 11826654
