package year2025.day04

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.CharGrid
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2025.Year2025Day

import scala.annotation.tailrec

type Input = CharGrid

given Parser[Input] = CharGrid.parser

object Day04 extends Year2025Day[Input](4, "Printing Department"):

  private def paperNeighborCount(papers: Set[Pos])(pos: Pos): Int =
    pos.nearAll.count(papers.contains)

  private def removable(papers: Set[Pos])(pos: Pos): Boolean =
    paperNeighborCount(papers)(pos) < 4

  def removeAllPossible(papers: Set[Pos]): Int =
    @tailrec
    def rec(current: Set[Pos], removedCount: Int = 0): Int =
      val (toRemove, next) = current.partition(removable(current))
      if toRemove.isEmpty then removedCount
      else rec(next, removedCount + toRemove.size)

    rec(papers)

  override def part1(papers: Input): EResult =
    val paperPositions = papers.allPosOf('@').toSet
    paperPositions.count(removable(paperPositions)).toRight

  override def part2(papers: Input): EResult =
    removeAllPossible(papers.allPosOf('@').toSet).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """..@@.@@@@.
        |@@@.@.@.@@
        |@@@@@.@.@@
        |@.@@@@..@.
        |@@.@@@@.@@
        |.@@@@@@@.@
        |.@.@.@.@@@
        |@.@@@.@@@@
        |.@@@@@@@@.
        |@.@.@@@.@.""".stripMargin,
      Some(13) -> Some(43)
    ),
    TestCase("Empty grid", "", Some(0) -> Some(0)),
  )

  override val expected: ExpectedResult =
    Some(1393) -> Some(8643)

@main def run(): Unit = Day04.runStandalone

//Year 2025 Day 04: Printing Department
//   === TEST: Official sample ===
// [V] Part 1: 13
// [V] Part 2: 43
//   === TEST: Empty grid ===
// [V] Part 1: 0
// [V] Part 2: 0
//
//=== Running on Real Data ===
//Year 2025 Day 04: Printing Department
//     Parse : [ 7.94ms | 581,94KB ]
// [V] Part 1: [ 38.2ms |   2,49MB ] -> 1393
// [V] Part 2: [ 266.ms |  58,86MB ] -> 8643
