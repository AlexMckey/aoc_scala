package year2025.day11

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.memo.{Cache, Memo}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2025.Year2025Day

type Device = String
type Input = Map[Device, List[Device]]

given Parser[List[Device]] = Parser.splitSeq(" +")
given Parser[(Device, List[Device])] = Parser.splitAs(": ")
given Parser[Input] = Parser.lines[(Device, List[Device])].map(_.toMap)

object Day11 extends Year2025Day[Input](11, "Reactor"):

  private def countPaths(
      devices: Input,
      from: Device,
      via: Set[Device],
      to: Device = "out"
  ): Long =
    given Cache[Device, Map[Set[Device], Long]] = Cache.empty

    val pathsFrom = Memo.recursive[Device, Map[Set[Device], Long]]: (device, recurse) =>
      val visitedRequired = if via.contains(device) then Set(device) else Set.empty
      if device == to then Map(visitedRequired -> 1L)
      else
        devices
          .getOrElse(device, Nil)
          .flatMap(recurse)
          .groupMapReduce(_._1 ++ visitedRequired)(_._2)(_ + _)

    pathsFrom(from).getOrElse(via, 0L)

  override def part1(data: Input): EResult =
    countPaths(data, "you", Set.empty).toRight

  override def part2(data: Input): EResult =
    countPaths(data, "svr", Set("fft", "dac")).toRight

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
    )
  )

  override val expected: ExpectedResult =
    Some(696L) -> Some(473741288064360L)

@main def run(): Unit = Day11.runStandalone

//Year 2025 Day 11: Reactor
//   === TEST: Official part 1 sample ===
// [V] Part 1: 5
// [V] Part 2: 0
//   === TEST: Official part 2 sample ===
// [V] Part 1: 0
// [V] Part 2: 2
//   === TEST: Missing route ===
// [V] Part 1: 0
// [V] Part 2: 0
//
//=== Running on Real Data ===
//Year 2025 Day 11: Reactor
//     Parse : [ 67.7ms |   2,37MB ]
// [V] Part 1: [ 29.1ms | 226,17KB ] -> 696
// [V] Part 2: [ 46.4ms |   1,00MB ] -> 473741288064360
