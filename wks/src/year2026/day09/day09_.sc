import mckey_lib.aoc_sol.input.{Loader, defaultConfig}
import mckey_lib.grid.CharGrid
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import Dir.asGridDir
import mckey_lib.collection.MapOps.swap
import mckey_lib.traverse.BFS

import scala.annotation.tailrec

//val s = "...#..\n......\nF...F.\nL..7..\n......\n...#.."
//val s = "F-7\n|#|\nL-J"
//val s = "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n.........."
val s = Loader(defaultConfig).loadData(2026,9).getOrElse("")

val grid: CharGrid = CharGrid.fromString(s)

val tiles: Set[Pos] = grid.iterator.collect { case (p, tile) if tile != '#' => p }.toSet
tiles.size
val edgesAt: Map[Pos, Set[Set[Pos]]] =
  tiles.map(p => p -> p.nearAxis.filter(tiles).map(q => Set(p, q)).toSet).toMap

case class Board(on: Set[Set[Pos]], off: Set[Set[Pos]]):
  def connected(p: Pos): Set[Set[Pos]] = edgesAt(p).intersect(on)
  def undecided(p: Pos): Set[Set[Pos]] = edgesAt(p).filterNot(e => on(e) || off(e))
  def linked(p: Pos): Set[Pos]   = connected(p).flatMap(_ - p)

val shapes: Map[Char, Set[Dir]] = Map(
  '|' -> "UD",
  '-' -> "LR",
  'F' -> "DR",
  '7' -> "DL",
  'L' -> "UR",
  'J' -> "UL"
).map((ch, cs) => ch -> cs.map(_.asGridDir).toSet)
val shapeOf: Map[Set[Dir], Char] = shapes.swap.get

val start: Board =
  val known = grid.iterator.collect { case (p, tile) if shapes.contains(tile) => p -> shapes(tile) }
  val on = known.flatMap((p, directions) => directions.map(d => Set(p, p + d))).toSet
  Board(on, known.flatMap((p, _) => edgesAt(p)).toSet -- on)

@tailrec
def settle(b: Board, todo: List[Pos]): Board =
  todo match
    case p :: rest =>
      val open      = b.undecided(p)
      val connected = b.connected(p).size
      val affected  = open.flatMap(_ - p).toList
      if open.isEmpty then settle(b, rest)
      else if connected == 2 then settle(b.copy(off = b.off ++ open), affected ++ rest)
      else if connected + open.size <= 2 then settle(b.copy(on = b.on ++ open), affected ++ rest)
      else settle(b, rest)
    case _ => b

def segments(b: Board): Map[Pos, Pos] =
  tiles.foldLeft(Map.empty[Pos, Pos]) { (segment, p) =>
    if segment.contains(p) then segment
    else segment ++ BFS(p, b.linked).floodFill.map(_ -> p)
  }

def earlyLoopEdges(b: Board): Set[Set[Pos]] =
  val segment = segments(b)
  if segment.values.toSet.size == 1 then Set.empty
  else tiles.flatMap(b.undecided).filter(_.map(segment).size == 1)

@tailrec
def repair(b: Board, singleLoop: Boolean, todo: List[Pos] = tiles.toList): Board =
  val settled = settle(b, todo)
  val closing = if singleLoop then earlyLoopEdges(settled) else Set.empty
  if closing.isEmpty then settled
  else repair(settled.copy(off = settled.off ++ closing), singleLoop, closing.flatten.toList)

val baseTime = Map(/*'#' -> 0, '.' -> 0, */'|' -> 2, '-' -> 3, 'F' -> 5, '7' -> 7, 'L' -> 11, 'J' -> 13)
def printTime(b: Board): Long =
  tiles.toList // a list, so equal print times aren't dropped
    .filter(b.connected(_).size == 2)
    .map(p => baseTime(shapeOf(b.linked(p).map(Dir.between(p,_)))).toLong * (1 + p.y + 1000 * p.x))
    .sum

val res1 = printTime(repair(start, singleLoop = false))
val res2 = printTime(repair(start, singleLoop = true))
