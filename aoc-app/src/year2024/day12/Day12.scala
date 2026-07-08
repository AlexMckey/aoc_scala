package year2024.day12

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.geometry.grid.Dir.*
import mckey_lib.geometry.grid.{Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.grid.CharGrid.given
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.traverse.BFS
import year2024.Year2024Day

type Input = CharGrid
type Region = Set[Pos]

object Day12 extends Year2024Day[Input](12, "Garden Groups"):

  private val smallSample =
    """AAAA
      |BBCD
      |BBCC
      |EEEC""".stripMargin

  private val holesSample =
    """OOOOO
      |OXOXO
      |OOOOO
      |OXOXO
      |OOOOO""".stripMargin

  private val eShapeSample =
    """EEEEE
      |EXXXX
      |EEEEE
      |EXXXX
      |EEEEE""".stripMargin

  private val nestedSample =
    """AAAAAA
      |AAABBA
      |AAABBA
      |ABBAAA
      |ABBAAA
      |AAAAAA""".stripMargin

  private val largeSample =
    """RRRRIICCFF
      |RRRRIICCCF
      |VVRRRCCFFF
      |VVRCCCJFFF
      |VVVVCJJCFE
      |VVIVCCJJEE
      |VVIIICJJEE
      |MIIIIIJJEE
      |MIIISIJEEE
      |MMMISSJEEE""".stripMargin

  private def regions(grid: Input): List[Region] =
    val neighbors = grid.near(Dirs.Axis)((g, from, to) => g(from) == g(to))
    BFS.components(grid.allPos.toSet)(neighbors)

  extension (region: Region)
    private def area: Long = region.size.toLong

    private def perimeter: Int =
      region.sumMap: pos =>
        Dirs.Axis.count(dir => !region(pos.toDir(dir)))

    private def sides: Int =
      region.sumMap: pos =>
        Dirs.Axis.count: dir =>
          !region(pos.toDir(dir)) &&
            (!region(pos.toDir(dir.rotR)) || region(pos.toDir(dir.rotR45)))

  private def totalPrice(grid: Input)(metric: Region => Int): Long =
    regions(grid).sumMap(region => region.area * metric(region))

  override def part1(grid: Input): EResult =
    totalPrice(grid)(_.perimeter).toRight

  override def part2(grid: Input): EResult =
    totalPrice(grid)(_.sides).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Small sample",
      smallSample,
      Some(140) -> Some(80)
    ),
    TestCase(
      "Holes sample",
      holesSample,
      Some(772) -> Some(436)
    ),
    TestCase(
      "E-shaped sample",
      eShapeSample,
      None -> Some(236)
    ),
    TestCase(
      "Nested sample",
      nestedSample,
      None -> Some(368)
    ),
    TestCase(
      "Large sample",
      largeSample,
      Some(1930) -> Some(1206)
    )
  )

  override val expected: ExpectedResult =
    Some(1377008L) -> Some(815788L)

@main def run(): Unit = Day12.runStandalone

//Year 2024 Day 12: Garden Groups
//   === TEST: Small sample ===
// [V] Part 1: 140
// [V] Part 2: 80
//   === TEST: Holes sample ===
// [V] Part 1: 772
// [V] Part 2: 436
//   === TEST: E-shaped sample ===
// [?] Part 1: 692
// [V] Part 2: 236
//   === TEST: Nested sample ===
// [?] Part 1: 1184
// [V] Part 2: 368
//   === TEST: Large sample ===
// [V] Part 1: 1930
// [V] Part 2: 1206
//
//=== Running on Real Data ===
//Year 2024 Day 12: Garden Groups
//     Parse : [ 7.62ms | 576,63KB ]
// [V] Part 1: [ 224.ms | 17,56MB ] -> 1377008
// [V] Part 2: [ 95.0ms | 5,86MB ] -> 815788
