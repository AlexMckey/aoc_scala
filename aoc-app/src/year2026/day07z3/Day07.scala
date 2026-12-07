package year2026.day07z3

import mckey_lib.aoc.*
import mckey_lib.algo.Z3Solver
import mckey_lib.algo.Z3Solver.*
import year2026.Year2026Day
import year2026.day07.Location
import year2026.day07.Location.*
import year2026.day07.Input

object Day07 extends Year2026Day[Input](7, "Lava Flows", "z3"):

  private def mentions(locations: Input, name: String): Boolean =
    locations.exists:
      case At(l, _) => l == name
      case Offset(l, _, from) => l == name || from == name
      case Between(l, a, b) => l == name || a == name || b == name

  private def locate(locations: Input, name: String, missing: AOCError): EResult =
    if !mentions(locations, name) then Left(missing)
    else
      val found = Z3Solver.reals:
        val names = locations.flatMap:
          case At(l, _) => Seq(l)
          case Offset(l, _, from) => Seq(l, from)
          case Between(l, a, b) => Seq(l, a, b)
        .distinct
        val xOf = names.map(label => label -> real(s"x_$label")).toMap
        val yOf = names.map(label => label -> real(s"y_$label")).toMap
        locations.foreach:
          case At(l, pos) =>
            xOf(l) === int(pos.x)
            yOf(l) === int(pos.y)
          case Offset(l, delta, from) =>
            xOf(l) === xOf(from) + int(delta.x)
            yOf(l) === yOf(from) + int(delta.y)
          case Between(l, a, b) =>
            xOf(l) * 2 === xOf(a) + xOf(b)
            yOf(l) * 2 === yOf(a) + yOf(b)
        uniqueInts(Seq(xOf(name), yOf(name)))
      found.collect { case Seq(x, y) => s"$x,$y" }
        .toRight(AOCError.RuntimeError(s"$name is not determined"))

  override def part1(data: Input): EResult =
    locate(data, "SHOVEL", AOCError.RuntimeError("SHOVEL not found"))

  override def part2(data: Input): EResult =
    locate(data, "X", AOCError.Unsolved("no barrel in this input"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B",
      Some("10185,13797") -> None,
    ),
  )

  override val expected: ExpectedResult = Some("10364,15127") -> Some("17387,11625")

@main def run(): Unit = Day07.runStandalone

//Year 2026 Day 07 z3: Lava Flows
//   === TEST: Test1 ===
// [V] Part 1: 10185,13797
// [?] Part 2: no barrel in this input
//
//=== Running on Real Data ===
//Year 2026 Day 07 z3: Lava Flows
//     Parse : [ 41.1ms |    3,37MB ]
// [V] Part 1: [ 215.ms |    1,73MB ] -> 10364,15127
// [V] Part 2: [ 209.ms |    1,64MB ] -> 17387,11625
