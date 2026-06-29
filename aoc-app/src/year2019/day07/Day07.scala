package year2019.day07

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day
import year2019.intcode.{IntcodeComputer, IntcodeState, Program, RunResult}

given Parser[Program] = Parser.longs.map(_.toVector)

object Day07 extends Year2019Day[Program](7, "Amplification Circuit"):

  private def init(program: Program, phaseSettings: IndexedSeq[Int]): IndexedSeq[IntcodeComputer] =
    phaseSettings.map: phase =>
      val computer = IntcodeComputer(program)
      computer.run(List(phase.toLong))
      computer

  private def run(signal: Long, amplifiers: IndexedSeq[IntcodeComputer]): Long =
    amplifiers.foldLeft(signal): (nextSignal, amplifier) =>
      amplifier.runUntilOutput(List(nextSignal)) match
        case RunResult.Output(value) => value
        case RunResult.Stopped(_)    => nextSignal

  private def runWithFeedback(signal: Long, amplifiers: IndexedSeq[IntcodeComputer]): Long =
    var currentSignal = signal
    while amplifiers.last.state != IntcodeState.Halted do
      currentSignal = run(currentSignal, amplifiers)
    currentSignal

  private def findMax(
      program: Program,
      phases: Range,
      runAmplifiers: (Long, IndexedSeq[IntcodeComputer]) => Long
  ): Long =
    phases.permutations
      .map: phaseSettings =>
        val amplifiers = init(program, phaseSettings)
        runAmplifiers(0L, amplifiers)
      .max

  override def part1(program: Program): EResult =
    findMax(program, 0 to 4, run).toRight

  override def part2(program: Program): EResult =
    findMax(program, 5 to 9, runWithFeedback).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Linear sample 1",
      "3,15,3,16,1002,16,10,16,1,16,15,15,4,15,99,0,0",
      Some(43210L) -> None
    ),
    TestCase(
      "Linear sample 2",
      "3,23,3,24,1002,24,10,24,1002,23,-1,23,101,5,23,23,1,24,23,23,4,23,99,0,0",
      Some(54321L) -> None
    ),
    TestCase(
      "Linear sample 3",
      "3,31,3,32,1002,32,10,32,1001,31,-2,31,1007,31,0,33,1002,33,7,33,1,33,31,31,1,32,31,31,4,31,99,0,0,0",
      Some(65210L) -> None
    ),
    TestCase(
      "Feedback sample 1",
      "3,26,1001,26,-4,26,3,27,1002,27,2,27,1,27,26,27,4,27,1001,28,-1,28,1005,28,6,99,0,0,5",
      None -> Some(139629729L)
    ),
    TestCase(
      "Feedback sample 2",
      "3,52,1001,52,-5,52,3,53,1,52,56,54,1007,54,5,55,1005,55,26,1001,54,-5,54,1105,1,12,1,53,54,53,1008,54,0,55,1001,55,1,55,2,53,55,53,4,53,1001,56,-1,56,1005,56,6,99,0,0,0,0,10",
      None -> Some(18216L)
    )
  )

  override val expected: ExpectedResult =
    Some(422858L) -> Some(14897241L)

@main def run(): Unit = Day07.runStandalone

//Year 2019 Day 07: Amplification Circuit
//   === TEST: Linear sample 1 ===
// [V] Part 1: 43210
// [?] Part 2: 98765
//   === TEST: Linear sample 2 ===
// [V] Part 1: 54321
// [?] Part 2: -1234
//   === TEST: Linear sample 3 ===
// [V] Part 1: 65210
// [?] Part 2: 76543
//   === TEST: Feedback sample 1 ===
// [?] Part 1: -26
// [V] Part 2: 139629729
//   === TEST: Feedback sample 2 ===
// [?] Part 1: 20
// [V] Part 2: 18216
//
//=== Running on Real Data ===
//Year 2019 Day 07: Amplification Circuit
//     Parse : [ 4.67ms |  620,77KB ]
// [V] Part 1: [ 35.5ms |    2,45MB ] -> 422858
// [V] Part 2: [ 51.4ms | 1001,13KB ] -> 14897241
