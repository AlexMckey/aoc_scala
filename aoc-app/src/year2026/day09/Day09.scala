package year2026.day09

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2026.Year2026Day
import mckey_lib.grid.CharGrid
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import Dir.asGridDir
import mckey_lib.collection.MapOps.swap
import mckey_lib.traverse.BFS

import scala.annotation.tailrec

val shapes: Map[Char, Set[Dir]] = Map(
  '|' -> "UD",
  '-' -> "LR",
  'F' -> "DR",
  '7' -> "DL",
  'L' -> "UR",
  'J' -> "UL"
).map((ch, cs) => ch -> cs.map(_.asGridDir).toSet)
val shapeOf: Map[Set[Dir], Char] = shapes.swap.get

case class Mainboard(input: String):
  private val grid = CharGrid.fromString(input)
  private val tiles: Set[Pos] = grid.iterator.collect { case (p, tile) if tile != '#' => p }.toSet
  private val edgesAt: Map[Pos, Set[Set[Pos]]] =
    tiles.map(p => p -> p.nearAxis.filter(tiles).map(q => Set(p, q)).toSet).toMap

  case class Board(on: Set[Set[Pos]], off: Set[Set[Pos]]):
    def connected(p: Pos): Set[Set[Pos]] = edgesAt(p).intersect(on)
    def undecided(p: Pos): Set[Set[Pos]] = edgesAt(p).filterNot(e => on(e) || off(e))
    def linked(p: Pos): Set[Pos]   = connected(p).flatMap(_ - p)

  val start: Board =
    val known = grid.iterator.collect { case (p, tile) if shapes.contains(tile) => p -> shapes(tile) }
    val on = known.flatMap((p, directions) => directions.map(d => Set(p, p + d))).toSet
    Board(on, known.flatMap((p, _) => edgesAt(p)).toSet -- on)

  @tailrec
  private def settle(b: Board, todo: List[Pos]): Board =
    todo match
      case p :: rest =>
        val open = b.undecided(p)
        val connected = b.connected(p).size
        val affected = open.flatMap(_ - p).toList
        if open.isEmpty then settle(b, rest)
        else if connected == 2 then settle(b.copy(off = b.off ++ open), affected ++ rest)
        else if connected + open.size <= 2 then settle(b.copy(on = b.on ++ open), affected ++ rest)
        else settle(b, rest)
      case _ => b

  private def earlyLoopEdges(b: Board): Set[Set[Pos]] =
    val parts = BFS.components(tiles)(b.linked)
    if parts.sizeIs <= 1 then Set.empty
    else
      val segment = parts.iterator.zipWithIndex.flatMap((part, id) => part.iterator.map(_ -> id)).toMap
      tiles.flatMap(b.undecided).filter(_.map(segment).sizeIs == 1)

  @tailrec
  private def repair(b: Board, singleLoop: Boolean, todo: List[Pos] = tiles.toList): Board =
    val settled = settle(b, todo)
    val closing = if singleLoop then earlyLoopEdges(settled) else Set.empty
    if closing.isEmpty then settled
    else repair(settled.copy(off = settled.off ++ closing), singleLoop, closing.flatten.toList)

  private val baseTime: Map[Char, Year] = Map('|' -> 2, '-' -> 3, 'F' -> 5, '7' -> 7, 'L' -> 11, 'J' -> 13)

  def printTime(singleLoop: Boolean = false): Long =
    val b = repair(start, singleLoop)
    tiles
      .filter(b.connected(_).size == 2)
      .sumMap(p => baseTime(shapeOf(b.linked(p).map(Dir.between(p, _)))).toLong * (1 + p.y + 1000 * p.x))

object Day09 extends Year2026Day[Rest](9, "Peaceful Parlor"):

  override def part1(input: String): EResult =
    Mainboard(input).printTime().toRight

  override def part2(input: String): EResult =
    Mainboard(input).printTime(singleLoop = true).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "...#..\n......\nF...F.\nL..7..\n......\n...#..",
      Some(290521) -> Some(662985),
    ),
    TestCase(
      "Test1", "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n..........",
      Some(1853455) -> Some(2663193),
    ),
  )

  override val expected: ExpectedResult = Some(7968858132L) -> Some(8735546897L)

@main def run(): Unit = Day09.runStandalone

//Year 2026 Day 09: Peaceful Parlor
//   === TEST: Test1 ===
// [V] Part 1: 290521
// [V] Part 2: 662985
//   === TEST: Test1 ===
// [V] Part 1: 1853455
// [V] Part 2: 2663193
//
//=== Running on Real Data ===
//Year 2026 Day 09: Peaceful Parlor
//     Parse : [ 0.06ms |  698,79KB ]
// [V] Part 1: [ 373.ms |   65,41MB ] -> 7968858132
// [V] Part 2: [ 699.ms |   30,06MB ] -> 8735546897
