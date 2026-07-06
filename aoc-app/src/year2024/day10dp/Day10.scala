package year2024.day10dp

import year2024.Year2024Day
import mckey_lib.Neighbors
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.geometry.grid.{Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight

type Input = CharGrid

object Day10 extends Year2024Day[Input](10, "Hoof It", "dp"):

  private val sampleInput =
    """89010123
      |78121874
      |87430965
      |96549874
      |45678903
      |32019012
      |01329801
      |10456732""".stripMargin

  private def starts(grid: Input): Iterator[Pos] =
    grid.allPosOf('0')

  private def nextSteps(grid: Input): Neighbors[Pos] =
    grid.near(Dirs.Axis)((g, from, to) => g(to) - g(from) == 1)

  private def byHeight[A](grid: Input)(peak: Pos => A)(combine: Iterable[A] => A): Map[Pos, A] =
    val neighbors = nextSteps(grid)
    val initial = grid.allPosOf('9').map(pos => pos -> peak(pos)).toMap
    (8 to 0 by -1).foldLeft(initial): (values, height) =>
      grid.allPosOf((height + '0').toChar).foldLeft(values): (acc, pos) =>
        acc.updated(pos, combine(neighbors(pos).flatMap(acc.get)))

  private def terminalSets(grid: Input): Map[Pos, Set[Pos]] =
    byHeight(grid)(Set(_))(_.foldLeft(Set.empty)(_ ++ _))

  private def pathCounts(grid: Input): Map[Pos, Int] =
    byHeight(grid)(_ => 1)(_.sum)

  private def trailheadTotal[A](grid: Input, values: Map[Pos, A], missing: A)(score: A => Int): Int =
    starts(grid).sumMap(start => score(values.getOrElse(start, missing)))

  override def part1(grid: Input): EResult =
    trailheadTotal(grid, terminalSets(grid), Set.empty[Pos])(_.size).toRight

  override def part2(grid: Input): EResult =
    trailheadTotal(grid, pathCounts(grid), 0)(identity).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(36) -> Some(81)
    )
  )

  override val expected: ExpectedResult =
    Some(674) -> Some(1372)

@main def run(): Unit = Day10.runStandalone

//Year 2024 Day 10 dp: Hoof It
//   === TEST: Sample ===
// [V] Part 1: 36
// [V] Part 2: 81
//
//=== Running on Real Data ===
//Year 2024 Day 10 dp: Hoof It
//     Parse : [ 3.41ms |  586,84KB ]
// [V] Part 1: [ 137.ms |    1,50MB ] -> 674
// [V] Part 2: [ 27.3ms |    4,80MB ] -> 1372
