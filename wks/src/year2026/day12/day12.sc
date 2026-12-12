import mckey_lib.NeighborsWithCost
import mckey_lib.aoc_sol.input.{Loader, defaultConfig}
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.parser.{Parse, fmt}
import mckey_lib.syntax.*
import mckey_lib.traverse.{BFS, Dijkstra}

//val s = "Room \"T\":\n\n92tt9\n2929t\nTTt2T\nttt29\n99t9t\n\n##.##\n##..#\n..#..\n#...#\n##.##\n\n\nRoom \"t\":\n\nt9tt9\n9t2tt\nt9t9t\ntt22t\n9tt29\n\n##.##\n##..#\n..#..\n#..##\n##.##\n\n\nRoom \"9\":\n\n92229\nttt9t\nt2ttt\nt9t29\n9tt9t\n\n##.##\n###.#\n..#..\n#.###\n##.##\n\n\nRoom \"2\":\n\n92299\n222t2\n222t2\n9t222\n29229\n\n##.##\n#..##\n..#..\n##..#\n##.##"
val s = Loader(defaultConfig).loadData(2026,12).getOrElse("")

@fmt("Room \"{name}\":\n\n{rec}\n\n{mun}")
case class Room(name: Char, rec: CharGrid, mun: CharGrid) derives Parse:
  val munCenterPos = rec.dimensions / 2
  val munExists = mun.bounds.edgePositions.filterNot(p => mun(p) == '#')
  def munExitName(p: Pos): String = Dir.between(munCenterPos, p).name
  val munNeighbors = mun.near(Dirs.Axis)((g,p,n) => g(n) != '#')
  val munExitDistances = munExists.toList.combinations(2)
    .map(l => l.map(munExitName).toSet ->
      BFS(l(0), munNeighbors).search(l(1)).map(_._2))
    .toMap
//  def expand: CharGrid =
//    rec.map(ch => rooms(ch).toString)

val Right(rs) = summon[Parse[Room]].sepBy("\n\n\n").parse(s).runtimeChecked
val rooms = rs.map(r => r.name -> r).toMap

val r1: Room = rooms('T')

val dm1 = r1.rec.dimensions
List.tabulate(dm1.x, dm1.y)((i,j) => rooms(r1.rec(Pos(j,i))).rec)

val r1m: CharGrid = r1.mun
val r1c = r1m.dimensions / 2
val r1mes = r1m.bounds.edgePositions.filter(p => r1m(p) != '#').toList
def r1pn(p: Pos): String = Dir.between(r1c, p).name
r1mes.map(r1pn)
val r1n = r1m.near(Dirs.Axis)((g,p,n) => g(n) != '#')
val r1ds = r1mes.combinations(2).map{ case List(a,b,_*) => Set(r1pn(a),r1pn(b)) -> BFS(a,r1n).search(b).map(_._2) }.toList
r1.munExitDistances
rs(1).munExitDistances
rs(2).munExitDistances
rs(3).munExitDistances

val r1r = r1.rec
val recStarts = r1r.allPosWhere((p,_) => p.x == 0).map(Dir.W.name -> _).toList
val recEnds = r1r.allPosWhere((p,_) => p.x == r1r.dimensions.x-1).map(Dir.W.name -> _).toList
val r1s1 = recStarts(0)
val rc1 = r1.rec(r1s1._2)
val rc1r: Room = rooms(rc1)
Dirs.Axis
  .filter(d => r1r.contains(r1s1._2 + d))
  .map(d =>d.name -> rc1r.munExitDistances(Set(r1s1._1, d.name)))
  .filterNot(_._2.isEmpty)
  .map((d, dist) => d -> dist.get)

val r1s2 = recStarts(1)
val rc2 = r1.rec(r1s2._2)
val rc2r: Room = rooms(rc2)
Dirs.Axis
  .filter(d => r1r.contains(r1s2._2 + d))
  .map(d => d.name -> rc2r.munExitDistances(Set(r1s2._1, d.name)))
  .filterNot(_._2.isEmpty)
  .map((d, dist) => d -> dist.get)

val r1s3 = recStarts(2)
val rc3 = r1.rec(r1s3._2)
val rc3r: Room = rooms(rc3)
Dirs.Axis
  .filter(d => r1r.contains(r1s3._2 + d))
  .map(d => d.name -> rc3r.munExitDistances(Set(r1s3._1, d.name)))
  .filterNot(_._2.isEmpty)
  .map((d, dist) => d -> dist.get)

def rrn(curRoom: Room): NeighborsWithCost[(String, Pos)] = (fromDir: String, curPos: Pos) =>
  val munRoom: Room = rooms(curRoom.rec(curPos))
  Dirs.Axis
    //.filter(d => curRoom.rec.contains(curPos + d))
    .map(d => d -> munRoom.munExitDistances.getOrElse(Set(fromDir, d.name), None))
    .filterNot(_._2.isEmpty)
    .map((d, dist) => (d.flip.name, curPos + d) -> (dist.get+1))

rrn(r1)(recStarts(3))

rrn(r1)("W" -> Pos(0,2))
rrn(r1)("W" -> Pos(1,2))
rrn(r1)("W" -> Pos(2,2))
rrn(r1)("N" -> Pos(2,3))
rrn(r1)("W" -> Pos(3,3))
rrn(r1)("S" -> Pos(3,2))
rrn(r1)("W" -> Pos(4,2))
r1.rec.dimensions.x
r1.rec.width

def searchPath(room: Room): Int = {
  val starts = room.rec.allPosWhere((p, _) => p.x == 0).map(Dir.W.name -> _)
  val res: Iterator[Option[Int]] = starts
    .map(start =>
      Dijkstra[(String, Pos)](start, rrn(room))
        .search((st, _) => st._2.x == room.rec.width)
    .map(_._2)
  )
  res.map(_.getOrElse(Int.MaxValue)).min
}

searchPath(r1)

/** Same shape as `Room.munExitDistances`: cost to pass between two outer sides.
  * The final step off the grid is the `+1` already added by `rrn`, so it is not stored.
  */
type ExitDistances = Map[Set[String], Option[Int]]

def nextExits(costs: Char => ExitDistances): Map[Char, ExitDistances] =
  val sides = List(Dir.N, Dir.E, Dir.S, Dir.W).map(_.name)

  def onEdge(side: String, p: Pos, width: Int, height: Int): Boolean = side match
    case "W" => p.x == 0
    case "E" => p.x == width - 1
    case "N" => p.y == 0
    case "S" => p.y == height - 1
    case _   => false

  def offEdge(side: String, p: Pos, width: Int, height: Int): Boolean = side match
    case "W" => p.x == -1
    case "E" => p.x == width
    case "N" => p.y == -1
    case "S" => p.y == height
    case _   => false

  def shorter(left: Option[Int], right: Option[Int]): Option[Int] =
    left.fold(right)(x => right.fold(Some(x))(y => Some(x.min(y))))

  def roomExits(room: Room): ExitDistances =
    val rec = room.rec
    val width = rec.width
    val height = rec.height
    val neighbors: NeighborsWithCost[(String, Pos)] = (fromDir, curPos) =>
      if curPos.x < 0 || curPos.y < 0 || curPos.x >= width || curPos.y >= height then Nil
      else
        val table = costs(rec(curPos))
        Dirs.Axis.flatMap: d =>
          table.get(Set(fromDir, d.name)).flatten.map: dist =>
            (d.flip.name -> (curPos + d)) -> (dist + 1)

    def cross(entry: String, exit: String): Option[Int] =
      val found =
        rec.allPosWhere((p, _) => onEdge(entry, p, width, height)).flatMap: pos =>
          Dijkstra(entry -> pos, neighbors)
            .search((st, _) => offEdge(exit, st._2, width, height))
            .map(_._2)
      found.minOption.map(_ - 1)

    sides.combinations(2).map: pair =>
      val a = pair.head
      val b = pair.last
      Set(a, b) -> shorter(cross(a, b), cross(b, a))
    .toMap

  rooms.map((name, room) => name -> roomExits(room))

val level1 = nextExits(ch => rooms(ch).munExitDistances)
level1('T')(Set("W", "E"))

//val level9 = (1 to 9).foldLeft(rooms.map((name, room) => name -> room.munExitDistances)): (tables, _) =>
//  nextExits(tables.apply)
//level9('T')(Set("W", "E"))

math.pow(5,9)
