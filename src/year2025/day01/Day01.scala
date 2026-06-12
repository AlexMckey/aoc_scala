package year2025.day01

import year2025.Year2025Day
import aoc_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import TestCase.RealCase
import aoc_lib.parser.Parser
import aoc_lib.impl.EitherOps.toRight
import aoc_lib.impl.IntOps.%%

type Input = List[Int]

given rotation: Parser[Int] = s =>
  (s.tail.toInt * (if s.head == 'L' then -1 else 1)).toRight

given parser: Parser[Input] = Parser.lines

object Day01 extends Year2025Day[Input](1, "Secret Entrance"):

  private def countZeros(rots: Input) =
    rots.scanLeft(50)(_ + _).map(_ %% 100).count(_ == 0)

  private def countCrosses(rots: Input): Int =
    rots
      .foldLeft(50 -> 0):
        case ((cur, cnt), rot) =>
          val newCur = (cur + rot) %% 100
          val zeroCnt = if newCur == 0 ||
            rot > 0 && newCur < cur ||
            rot < 0 && cur != 0 && newCur > cur then 1 else 0
          (newCur, cnt + rot.abs / 100 + zeroCnt)
      ._2

  override def part1(rots: Input): EResult =
    countZeros(rots).toRight

  override def part2(rots: Input): EResult =
    countCrosses(rots).toRight
    //countZeros(rots.flatMap(rot => List.fill(rot.abs)(rot.sign))).toRight //simple

  override val Tests: List[TestCase] = List(
    TestCase("Test1", "L68\nL30\nR48\nL5\nR60\nL55\nL1\nL99\nR14\nL82", Some(3) -> Some(6)),
    TestCase("Test2", "R1000", Some(0) -> Some(10)),
    TestCase("Test3", "L1000", Some(0) -> Some(10)),
  )

  override val Expected: ExpectedResult = Some(1180) -> Some(6892)

@main def run(): Unit = Day01.runStandalone

//Year 2025 Day 01: Secret Entrance
//   === TEST: Test1 ===
// [V] Part 1: 3
// [V] Part 2: 6
//   === TEST: Test2 ===
// [V] Part 1: 0
// [V] Part 2: 10
//   === TEST: Test3 ===
// [V] Part 1: 0
// [V] Part 2: 10
//
//=== Running on Real Data ===
//Year 2025 Day 01: Secret Entrance
//     Parse : [ 19.7ms |    1,76MB ]
// [V] Part 1: [ 1.93ms |  363,70KB ] -> 1180
// [V] Part 2: [ 2.38ms |  389,24KB ] -> 6892
// [V] Part 2: [ 167.ms |   60,29MB ] -> 6892 (simple)