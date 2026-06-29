package year2025.day11alt

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.{productMap, sumMap}
import mckey_lib.collection.IterableOps.slidingPairs
import mckey_lib.memo.{Cache, Memo}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2025.Year2025Day

type Device = String
type Input = Map[Device, List[Device]]

given Parser[List[Device]] = Parser.splitSeq(" +")
given Parser[(Device, List[Device])] = Parser.splitAs(": ")
given Parser[Input] = Parser.lines[(Device, List[Device])].map(_.toMap)

object Day11 extends Year2025Day[Input](11, "Reactor", "waypt"):

  private def countPaths(devices: Input, from: Device, to: Device): Long =
    given Cache[Device, Long] = Cache.empty

    val pathsFrom = Memo.recursive[Device, Long]: (device, recurse) =>
      if device == to then 1L
      else devices.getOrElse(device, Nil).sumMap(recurse)

    pathsFrom(from)

  override def part1(data: Input): EResult =
    countPaths(data, "you", "out").toRight

  override def part2(data: Input): EResult =
    val waypointOrders = List(
      List("svr", "dac", "fft", "out"),
      List("svr", "fft", "dac", "out")
    )

    waypointOrders
      .sumMap: waypoints =>
        waypoints.slidingPairs.productMap((from, to) => countPaths(data, from, to))
      .toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official part 1 sample",
      """aaa: you hhh
        |you: bbb ccc
        |bbb: ddd eee
        |ccc: ddd eee fff
        |ddd: ggg
        |eee: out
        |fff: out
        |ggg: out
        |hhh: ccc fff iii
        |iii: out""".stripMargin,
      Some(5L) -> Some(0L)
    ),
    TestCase(
      "Official part 2 sample",
      """svr: aaa bbb
        |aaa: fft
        |fft: ccc
        |bbb: tty
        |tty: ccc
        |ccc: ddd eee
        |ddd: hub
        |hub: fff
        |eee: dac
        |dac: fff
        |fff: ggg hhh
        |ggg: out
        |hhh: out""".stripMargin,
      Some(0L) -> Some(2L)
    ),
    TestCase(
      "Missing route",
      "you: nowhere",
      Some(0L) -> Some(0L)
    ),
    TestCase(
      "Waypoint segment products",
      """svr: a b
        |a: dac
        |b: dac
        |dac: c d
        |c: fft
        |d: fft
        |fft: e f
        |e: out
        |f: out""".stripMargin,
      Some(0L) -> Some(8L)
    )
  )

  override val expected: ExpectedResult =
    Some(696L) -> Some(473741288064360L)

@main
def run(): Unit = Day11.runStandalone

//Year 2025 Day 11 waypt: Reactor
//   === TEST: Official part 1 sample ===
// [V] Part 1: 5
// [V] Part 2: 0
//   === TEST: Official part 2 sample ===
// [V] Part 1: 0
// [V] Part 2: 2
//   === TEST: Missing route ===
// [V] Part 1: 0
// [V] Part 2: 0
//   === TEST: Waypoint segment products ===
// [V] Part 1: 0
// [V] Part 2: 8
//
//=== Running on Real Data ===
//Year 2025 Day 11 waypt: Reactor
//     Parse : [ 28.7ms |   2,36MB ]
// [V] Part 1: [ 2.62ms | 220,93KB ] -> 696
// [V] Part 2: [ 28.9ms | 662,95KB ] -> 473741288064360
