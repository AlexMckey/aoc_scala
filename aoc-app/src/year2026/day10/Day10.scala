package year2026.day10

import mckey_lib.Neighbors
import mckey_lib.aoc.*
import mckey_lib.syntax.*
import mckey_lib.geometry.grid.{Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.traverse.{AStar, BFS}
import year2026.Year2026Day

object Day10 extends Year2026Day[List[CharGrid]](10, "Icy Expanse"):

  private type State = List[Pos]

  def eachNear(g: CharGrid): Neighbors[Pos] =
    g.near(Dirs.Axis)((g, _, n) => g(n) != '#')

  private def eachDist(g: CharGrid): Int =
    val robots = g.allPosOf('@')
    robots.map(p => BFS(p, eachNear(g)).search(g(_) == 'S').get._2).sum

  private def synchroDist(g: CharGrid): Int =
    val distToShelters = g.allPosOf('S').flatMap(p => BFS(p, eachNear(g)).traverse).toMap
    val state = g.allPosOf('@').toList
    def synchroNear(st: State): Iterable[State] =
      Dirs.Axis.map(d => st.map(p => if g.getOrElse(p + d, '#') != '#' then p + d else p))
    AStar.uniform(state, synchroNear)(cur => cur.maxMap(distToShelters))
      .search(_.forall(p => distToShelters(p) == 0))
      .get._2

  private def calcDists(gs: List[CharGrid])(f: CharGrid => Int): Long =
    gs.map(f).map(_.toLong).product

  override def part1(regions: List[CharGrid]): EResult =
    calcDists(regions)(eachDist).toRight

  override def part2(regions: List[CharGrid]): EResult =
    calcDists(regions)(synchroDist).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "###################\n#@#...#@....#@....#\n#.#.#.#.###.#.#####\n#...#.#.#.#.#.#...#\n#.#####.#.#.#.#.#.#\n#....S#...#S#...#S#\n###################\n\n#########################\n#@..#.#@....#@..#.#@....#\n#.###.#.#####.#.#.#####.#\n#.....#.#...#.#.#.#.#...#\n#####.#.#.###.###.#.#.###\n#....S#....S#....S#....S#\n#########################\n\n#########################\n#@..#...#@....#.#@......#\n#.#.#.#.#.#####.#.#.#####\n#.#...#.#.#.....#.#.....#\n#.#######.#.###.#.#####.#\n#...#...#.#...#.#.#...#.#\n#.#.#.###.###.#.#.###.#.#\n#.#....S#.....#S#...#..S#\n#########################",
      Some(48384L) -> Some(11424),
    ),
  )

  override val expected: ExpectedResult = Some(48467607552L) -> Some(1118870972L)

@main def run(): Unit = Day10.runStandalone

//Year 2026 Day 10: Icy Expanse
//   === TEST: Test1 ===
// [V] Part 1: 48384
// [V] Part 2: 11424
//
//=== Running on Real Data ===
//Year 2026 Day 10: Icy Expanse
//     Parse : [ 3.48ms |  627,82KB ]
// [V] Part 1: [ 10.4ms |    1,67MB ] -> 48467607552
// [V] Part 2: [ 942.ms |   32,32MB ] -> 1118870972
