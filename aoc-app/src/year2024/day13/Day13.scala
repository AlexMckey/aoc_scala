package year2024.day13

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos
import mckey_lib.collection.sumMap
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

case class ClawMachine(a: Pos, b: Pos, p: Pos):
  def solve(offset: Long = 0L, maxPresses: Long = Long.MaxValue): Option[(Long, Long)] =
    val px = p.x.toLong + offset
    val py = p.y.toLong + offset
    val (an, ad) = (b.x * py - b.y * px, b.x.toLong * a.y - b.y.toLong * a.x)
    val (bn, bd) = (a.x * py - a.y * px, a.x.toLong * b.y - a.y.toLong * b.x)
    Option.when(bd != 0 && bn % bd == 0 && ad != 0 && an % ad == 0)(an / ad -> bn / bd)
      .filter((a, b) => a >= 0 && b >= 0 && a <= maxPresses && b <= maxPresses)

type Input = List[ClawMachine]

given Parser[ClawMachine] = Parser.ints.map: v =>
  ClawMachine(Pos(v(0), v(1)), Pos(v(2), v(3)), Pos(v(4), v(5)))
given parser: Parser[Input] = Parser.blocks[ClawMachine]

object Day13 extends Year2024Day[Input](13, "Claw Contraption"):

  override def part1(data: Input): EResult =
    data.flatMap(_.solve(maxPresses = 100)).sumMap((a, b) => a * 3 + b).toRight

  override def part2(data: Input): EResult =
    data.flatMap(_.solve(10000000000000L)).sumMap((a, b) => a * 3 + b).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      """Button A: X+94, Y+34
        |Button B: X+22, Y+67
        |Prize: X=8400, Y=5400
        |
        |Button A: X+26, Y+66
        |Button B: X+67, Y+21
        |Prize: X=12748, Y=12176
        |
        |Button A: X+17, Y+86
        |Button B: X+84, Y+37
        |Prize: X=7870, Y=6450
        |
        |Button A: X+69, Y+23
        |Button B: X+27, Y+71
        |Prize: X=18641, Y=10279""".stripMargin,
      Some(480L) -> Some(875318608908L)
    ),
    TestCase(
      "Part 1 press limit",
      """Button A: X+1, Y+0
        |Button B: X+0, Y+1
        |Prize: X=101, Y=1""".stripMargin,
      Some(0L) -> None
    )
  )

  override val expected: ExpectedResult = Some(28138L) -> Some(108394825772874L)

@main def run(): Unit = Day13.runStandalone

//Year 2024 Day 13: Claw Contraption
//   === TEST: Sample ===
// [V] Part 1: 480
// [V] Part 2: 875318608908
//   === TEST: Part 1 press limit ===
// [V] Part 1: 0
// [?] Part 2: 40000000000304
//
//=== Running on Real Data ===
//Year 2024 Day 13: Claw Contraption
//     Parse : [ 45.4ms | 1,28MB ]
// [V] Part 1: [ 1.70ms | 220,68KB ] -> 28138
// [V] Part 2: [ 1.44ms | 73,57KB ] -> 108394825772874
