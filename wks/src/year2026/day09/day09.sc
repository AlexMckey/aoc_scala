import mckey_lib.aoc_sol.input.{Loader, defaultConfig}
import mckey_lib.grid.CharGrid
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import Dir.asGridDir
import mckey_lib.collection.MapOps.swap

//val s = defaultDataLoader(2026,9).getOrElse("")
val s = "...#..\n......\nF...F.\nL..7..\n......\n...#.."

val g = CharGrid.fromString(s)
g(Pos(3,0))

val s0 = Dirs.Axis.toSet

val (empty, present) = g.iterator.partition(_._2 == '.')
val es = empty.map(_._1 -> s0).toList

val chDirs = Map(
  '-' -> "LR",
  '|' -> "UD",
  'F' -> "RD",
  '7' -> "LD",
  'L' -> "RU",
  'J' -> "LU",
).map((c,s) => c -> s.map(_.asGridDir).toSet)

val dirsToChar = chDirs.swap.get

val trueTiles = Map(
  'L' -> "-7J",
  'R' -> "-LF",
  'U' -> "|JL",
  'D' -> "|F7",
).map((c, s) => c.asGridDir -> s)

s0.filter(d => g.contains(Pos(0,0) + d) && !(g(Pos(0,0)+d) == '#'))

def removeEdgeAndBlocksDirs(ps: (Pos, Set[Dir])): (Pos, Set[Dir]) = {
  val (p, s) = ps
  p -> s.filter(d => g.contains(p + d) && !(g(p + d) == '#'))
}

def removeTiles(ps: (Pos, Set[Dir])): (Pos, Set[Dir]) =
  val (p, s) = removeEdgeAndBlocksDirs(ps)
  p -> s.filterNot(d =>
    //print(d)
    //print(" : ")
    //print(trueTiles(d))
    //print(" : ")
    //println(g(p + d))
    trueTiles(d).contains(g(p+d)))

val r1 = removeTiles(Pos(0,0) -> s0)
dirsToChar(r1._2)
val r2 = removeTiles(Pos(2,0) -> s0)
dirsToChar(r2._2)
val r3 = removeTiles(Pos(4,5) -> s0)
dirsToChar(r3._2)
val r4 = removeTiles(Pos(0,1) -> s0)
dirsToChar(r4._2)
val r5 = removeTiles(Pos(0,4) -> s0)
dirsToChar(r5._2)

def actTile(g:CharGrid, ps: (Pos, Set[Dir])): CharGrid =
  val (p, s) = removeTiles(ps)
  val char = dirsToChar.getOrElse(s, '.')
  g.updated(p, char)

val g1 = actTile(g, Pos(0,0) -> s0)

val g2 = es.foldLeft(g)((gacc, ps) =>
  val gnew = actTile(gacc, ps)
  gnew
)

g2(Pos(1,0))
g2(Pos(0,0))
removeTiles(Pos(1,0) -> s0)
actTile(g2, Pos(1,0) -> s0)

val es1 = g2.allPosOf('.').map(_ -> s0).toList

val g3 = es1.foldLeft(g2)((gacc, ps) =>
  val gnew = actTile(gacc, ps)
  gnew
)