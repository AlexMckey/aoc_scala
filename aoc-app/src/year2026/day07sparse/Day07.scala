package year2026.day07sparse

import mckey_lib.aoc.*
import mckey_lib.algo.SparseGaussian
import mckey_lib.algo.SparseGaussian.Equation
import mckey_lib.geometry.grid.Pos
import mckey_lib.rational.Rational
import year2026.Year2026Day
import year2026.day07.Location
import year2026.day07.Location.*
import year2026.day07.Input

object Day07 extends Year2026Day[Input](7, "Lava Flows", "sparse"):

  private def mentions(locations: Input, name: String): Boolean =
    locations.exists:
      case At(l, _) => l == name
      case Offset(l, _, from) => l == name || from == name
      case Between(l, a, b) => l == name || a == name || b == name

  private def coordinate(locations: Input, name: String, coord: Pos => Int): Option[Int] =
    val equations = locations.map:
      case At(l, pos) => Equation(coord(pos))(l -> 1)
      case Offset(l, delta, from) => Equation(coord(delta))(l -> 1, from -> -1)
      case Between(l, a, b) => Equation(0)(l -> 2, a -> -1, b -> -1)
    SparseGaussian.solve(equations).flatMap(_.fixed(name)).flatMap(asInt)

  private def asInt(value: Rational): Option[Int] =
    if value.denominator == BigInt(1) && value.numerator.isValidInt then Some(value.numerator.toInt)
    else None

  private def locate(locations: Input, name: String, missing: AOCError): EResult =
    if !mentions(locations, name) then Left(missing)
    else
      val point =
        for
          x <- coordinate(locations, name, _.x)
          y <- coordinate(locations, name, _.y)
        yield s"$x,$y"
      point.toRight(AOCError.RuntimeError(s"$name is not determined"))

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

//Year 2026 Day 07 sparse: Lava Flows
//   === TEST: Test1 ===
// [V] Part 1: 10185,13797
// [?] Part 2: no barrel in this input
//
//=== Running on Real Data ===
//Year 2026 Day 07 sparse: Lava Flows
//     Parse : [ 32.0ms |    3,54MB ]
// [V] Part 1: [ 438.ms |   19,31MB ] -> 10364,15127
// [V] Part 2: [ 304.ms |   77,23MB ] -> 17387,11625
