package year2024.day14

import year2024.Year2024Day
import mckey_lib.Pos
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.IterableOps.groupCount
import mckey_lib.geometry.grid.Dirs
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

case class Robot(p: Pos, v: Pos)

type Input = List[Robot]

given Parser[Robot] = Parser.matchedAs[Robot]("""p=(-?\d+,-?\d+) v=(-?\d+,-?\d+)""".r)
given parser: Parser[Input] = Parser.lines[Robot]

object Day14 extends Year2024Day[Input](14, "Restroom Redoubt"):

  private val RealRoom = Pos(101, 103)
  private val SampleRoom = Pos(11, 7)

  private def detectRoom(robots: Input): Pos =
    if robots.exists(_.p.x >= 11) then RealRoom else SampleRoom

  private def quadrantOf(p: Pos, center: Pos): Pos =
    val d = p - center
    Pos(d.x.sign, d.y.sign)

  private def safetyFactor(robots: List[Robot], room: Pos): Long =
    val center = room / 2
    val counts = robots
      .map(r => quadrantOf(r.p, center))
      .groupCount(identity)
    Dirs.Diag
      .map(dir => counts.getOrElse(dir.underlying, 0).toLong)
      .product

  override def part1(robots: Input): EResult =
    val room = detectRoom(robots)
    val moved = robots.map(r => Robot((r.p + r.v * 100) %% room, r.v))
    safetyFactor(moved, room).toRight

  override def part2(robots: Input): EResult =
    val room = detectRoom(robots)
    val rvs = robots.map(r => r.p -> r.v)
    val found =
      Iterator.range(1, room.x * room.y + 1).find: t =>
        val seen = collection.mutable.Set.empty[Pos]
        rvs.forall: (p, v) =>
          val pos = (p + v * t) %% room
          seen.add(pos)
    found.getOrElse(0).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      """p=0,4 v=3,-3
        |p=6,3 v=-1,-3
        |p=10,3 v=-1,2
        |p=2,0 v=2,-1
        |p=0,0 v=1,3
        |p=3,0 v=-2,-2
        |p=7,6 v=-1,-3
        |p=3,0 v=-1,-2
        |p=9,3 v=2,3
        |p=7,3 v=-1,2
        |p=2,4 v=2,-3
        |p=9,5 v=-3,-3""".stripMargin,
      Some(12L) -> None
    ),
    TestCase("Empty quadrants", "p=0,0 v=0,0", Some(0L) -> None)
  )

  override val expected: ExpectedResult = Some(229421808L) -> Some(6577L)

@main def run(): Unit = Day14.runStandalone

//Year 2024 Day 14: Restroom Redoubt
//   === TEST: Sample ===
// [V] Part 1: 12
// [?] Part 2: 1
//   === TEST: Empty quadrants ===
// [V] Part 1: 0
// [?] Part 2: 1
//
//=== Running on Real Data ===
//Year 2024 Day 14: Restroom Redoubt
//     Parse : [ 34.9ms | 1,49MB ]
// [V] Part 1: [ 4.78ms | 228,96KB ] -> 229421808
// [V] Part 2: [ 90.8ms | 36,04MB ] -> 6577
