package year2026.day03

import mckey_lib.aoc.*
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.{CharGrid, MapGrid}
import mckey_lib.syntax.*
import year2026.Year2026Day

type Input = MapGrid[Char]

object Day03 extends Year2026Day[Input](3, "Foggy Forest"):
  override val tests: List[TestCase] = List(
    TestCase("Test1", ".#..#\n.....\n.....\n.#..#\n.....", Some(1) -> None),
    TestCase("Test2", "#.###\n.##.#\n##.##\n.#.#.\n.##.#", Some(1) -> Some(5)),
    TestCase("Test3", "#...#\n.....\n..#.#\n.....\n#.#.#", Some(2) -> None),
    TestCase("Test4", ".##..\n.##.#\n.....\n#.##.\n..##.", Some(2) -> None),
    TestCase("Test5", "#.#.#\n.....\n#.#.#\n.....\n#.#.#", Some(5) -> Some(6)),
    TestCase("Test6", "#####\n#####\n#####\n#####\n#####", Some(30) -> None),
    TestCase("Test7", ".#...\n....#\n.....\n#....\n...#.", None -> Some(1)),
    TestCase("Test8", "....#..\n.......\n#......\n.......\n......#\n.......\n..#....", None -> Some(1)),
    TestCase("Test9", "#######\n#######\n#######\n#######\n#######\n#######\n#######", None -> Some(196)),
  )

  override val expected: ExpectedResult = Some(400) -> Some(2228)

  private def isSquare(g: MapGrid[Char], p1: Pos, p2: Pos): Boolean =
    val dd = p2 - p1
    val p3 = p2 + dd.rotR
    val p4 = p1 + dd.rotR
    g.contains(p3) && g.contains(p4)

  private def part(grid: Input, checkRotated: Boolean = false): Int =
    val ps = grid.allPos.toList
    val far = grid.bounds.toOption.get.ur
    ps.filterNot(p => p.y == far.y || p.x == far.x)
      .map: p1 =>
        ps.count: p2 =>
          (if checkRotated then p2.y >= p1.y else p2.y == p1.y) &&
            p2.x > p1.x &&
            isSquare(grid, p1, p2)
      .sum

  override def part1(g: Input): EResult =
    part(g, false).toRight

  override def part2(g: Input): EResult =
    part(g, true).toRight

@main def run(): Unit = Day03.runStandalone

//Year 2026 Day 03: Foggy Forest
//   === TEST: Test1 ===
// [V] Part 1: 1
// [?] Part 2: 1
//   === TEST: Test2 ===
// [V] Part 1: 1
// [V] Part 2: 5
//   === TEST: Test3 ===
// [V] Part 1: 2
// [?] Part 2: 2
//   === TEST: Test4 ===
// [V] Part 1: 2
// [?] Part 2: 3
//   === TEST: Test5 ===
// [V] Part 1: 5
// [V] Part 2: 6
//   === TEST: Test6 ===
// [V] Part 1: 30
// [?] Part 2: 50
//   === TEST: Test7 ===
// [?] Part 1: 0
// [V] Part 2: 1
//   === TEST: Test8 ===
// [?] Part 1: 0
// [V] Part 2: 1
//   === TEST: Test9 ===
// [?] Part 1: 91
// [V] Part 2: 196
//
//=== Running on Real Data ===
//Year 2026 Day 03: Foggy Forest
//     Parse : [ 15.1ms |    2,74MB ]
// [V] Part 1: [ 19.7ms |    1,46MB ] -> 400
// [V] Part 2: [ 37.8ms |   11,48MB ] -> 2228
