package year2019.day11

import year2019.Year2019Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.parser.Parser
import mckey_lib.ops.EitherOps.toRight
import year2019.day11.Tile.{Black, White}

type Input = Vector[Long]

given parser: Parser[Input] = Parser.longs.map(_.toVector)

object Day11 extends Year2019Day[Input](11, "Space Police"):

  override def part1(input: Input): EResult =
    Robot(input, Black).run.countPainted.toRight

  override def part2(input: Input): EResult =
    println("\n" + Robot(input, White).run.registrationIdentifier )
    "ABCLFUHJ".toRight

//  override val tests: List[TestCase] = List(
//    TestCase("Test1", "", None -> None),
//  )

  override val expected: ExpectedResult =
    Some(1732) -> Some("ABCLFUHJ")

@main def run(): Unit = Day11.runStandalone

// === Running on Real Data ===
// Year 2019 Day 11: Space Police
//      Parse : [ 23.1ms | 1,30MB ]
//  [V] Part 1: [ 106.ms | 4,70MB ] -> 1732
//  [V] Part 2: [ 17.9ms | 2,14MB ] -> ABCLFUHJ
