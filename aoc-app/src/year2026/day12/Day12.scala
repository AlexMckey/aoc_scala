package year2026.day12

import mckey_lib.aoc.*
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.syntax.*
import mckey_lib.traverse.{BFS, Dijkstra}
import year2026.Year2026Day

type ExitDistances = Map[Set[Dir], Long]

def door(side: Dir, size: Pos): Pos =
  val center = size / 2
  side match
    case Dir.W => Pos(0, center.y)
    case Dir.E => Pos(size.x - 1, center.y)
    case Dir.N => Pos(center.x, 0)
    case Dir.S => Pos(center.x, size.y - 1)

@fmt("Room \"{name}\":\n\n{rec}\n\n{mun}")
case class Room(name: Char, rec: CharGrid, mun: CharGrid) derives Parse:
  def exitDistances: ExitDistances =
    val doors =
      Dirs.Axis
        .map(side => side -> door(side, mun.dimensions))
        .filter((_, pos) => mun(pos) != '#')
    val neighbors = mun.near(Dirs.Axis)((g, _, next) => g(next) != '#')
    doors.allPairs.flatMap:
      case ((sideA, posA), (sideB, posB)) =>
        BFS(posA, neighbors).search(posB).map: (_, steps) =>
          Set(sideA, sideB) -> steps.toLong
    .toMap

  def exits(costs: Char => ExitDistances): ExitDistances =
    def shorter(left: Option[Long], right: Option[Long]): Option[Long] =
      left.fold(right)(x => right.fold(Some(x))(y => Some(x.min(y))))

    def cross(entry: Dir, exit: Dir): Option[Long] =
      val neighbors: ((Dir, Pos)) => Iterable[((Dir, Pos), Long)] = (fromDir, curPos) =>
        if !rec.contains(curPos) then Nil
        else
          val table = costs(rec(curPos))
          Dirs.Axis.flatMap: dir =>
            table.get(Set(fromDir, dir)).map: dist =>
              (dir.flip, curPos + dir) -> (dist + 1L)
      val goal = (exit.flip, door(exit, rec.dimensions) + exit)
      Dijkstra.long((entry, door(entry, rec.dimensions)), neighbors).distanceTo(goal).map(_ - 1L)

    Dirs.Axis.allPairs.flatMap: (a, b) =>
      shorter(cross(a, b), cross(b, a)).map(dist => Set(a, b) -> dist)
    .toMap

@fmt("{rooms:\n\n\n}")
case class Input(rooms: List[Room]) derives Parse:
  val byName: Map[Char, Room] = rooms.map(room => room.name -> room).toMap

  def westEast(expansions: Int): Option[Long] =
    val mundane = byName.map((name, room) => name -> room.exitDistances)
    val expanded = (1 to expansions + 1).foldLeft(mundane): (tables, _) =>
      byName.map((name, room) => name -> room.exits(tables.apply))
    expanded('T').get(Set(Dir.W, Dir.E))

object Day12 extends Year2026Day[Input](12, "Unfathomable Workshop"):

  private val Expansions = 8

  override def part1(data: Input): EResult =
    data.westEast(Expansions).get.toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      """Room "T":
        |
        |92tt9
        |2929t
        |TTt2T
        |ttt29
        |99t9t
        |
        |##.##
        |##..#
        |..#..
        |#...#
        |##.##
        |
        |
        |Room "t":
        |
        |t9tt9
        |9t2tt
        |t9t9t
        |tt22t
        |9tt29
        |
        |##.##
        |##..#
        |..#..
        |#..##
        |##.##
        |
        |
        |Room "9":
        |
        |92229
        |ttt9t
        |t2ttt
        |t9t29
        |9tt9t
        |
        |##.##
        |###.#
        |..#..
        |#.###
        |##.##
        |
        |
        |Room "2":
        |
        |92299
        |222t2
        |222t2
        |9t222
        |29229
        |
        |##.##
        |#..##
        |..#..
        |##..#
        |##.##
        |""".stripMargin,
      Some(19472200L) -> None,
    ),
  )

  override val expected: ExpectedResult = Some(999931864271214L) -> None

@main def run(): Unit = Day12.runStandalone

//Year 2026 Day 12: Unfathomable Workshop
//   === TEST: Sample ===
// [V] Part 1: 19472200
// [?] Part 2: Not implemented yet
//
//=== Running on Real Data ===
//Year 2026 Day 12: Unfathomable Workshop
//     Parse : [ 8.88ms |  692,37KB ]
// [?] Part 1: [ 725.ms |   41,04MB ] -> 999931864271214
// [?] Part 2: [ 0.97ms | 1024,00KB ] -> Not implemented yet
