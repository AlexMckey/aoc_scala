import mckey_lib.aoc_sol.input.defaultConfig
import mckey_lib.geometry.grid.Pos
import mckey_lib.parser.{Line, Parse, fmt}

import scala.annotation.tailrec

@fmt("{from}-{other:comma}")
case class Wires(from: Int, other: Set[Int]) derives Parse:
  def connections: Set[(Int, Int)] =
    other.flatMap(to => List(from -> to, to -> from))


//val s = "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"
val s = mckey_lib.aoc_sol.input.Loader(defaultConfig).loadData(2026,6).getOrElse("")

val ws = summon[Parse[List[Wires]]].parse(s).getOrElse(List.empty)

val wiring = ws.flatMap(_.connections).groupMap(_._1)(_._2)
val corners = wiring.filter(_._2.size == 2).keys.toSet
val origin = corners.head

import mckey_lib.traverse.BFS
val fromO = BFS(origin, wiring).traverse
//val opposite = corners.filterNot(_ == origin).maxBy(fromO)
//val ops = fromO.maxBy(_._2)._1
//val fromP = BFS(ops, wiring).traverse
val next = corners.tail.minBy(fromO)
val fromS = BFS(next, wiring).traverse

val fo = fromO.toList.sortBy(_._2)//.toSet
//val side = fo.maxBy(_._2)._2/2
//val fp = fromP.toList.sortBy(_._2)//.toSet
val fs = fromS.toList.sortBy(_._2)//.toSet
val side = fs.maxBy(_._2)._2/2
fo.intersect(fs).find(_._2 == side)//.intersect(fp)
//fo.intersect(fp)(side/2-1)//.intersect(fp)
// val ds = (1 to 3).map(i => fromO(i) -> fromP(i))
val grid = fo.map((l,d) =>
  val x = (d - fromS(l) + side)/ 2
  l -> Pos(x, d - x)
).toMap

val os: List[Pos => Pos] =
  for
    flip <- List[Pos => Pos](identity, p => Pos(-p.x, p.y))
    cnt  <- List(0, 1, 2, 3)
  yield p => flip(p).rotL(cnt)

os.map(_(Pos(2,1)))

val anchors = Map(1 -> Pos(47, 30), 2 -> Pos(29, 59), 3 -> Pos(56, 35))
anchors.map((id,p) => grid(id))
//val anchors = Map(1 -> Pos(11, 20), 2 -> Pos(10, 22), 3 -> Pos(12, 20))
val place = Pos.allTransformations
  .map(orient => (light: Int) => anchors(1) + orient(grid(light) - grid(1)))
  .find(place => anchors.forall((light, p) => place(light) == p))
  .get
//place(7)
place(2026)
