import grid.*
import pos.Pos

//val s = "#.###\n.##.#\n##.##\n.#.#.\n.##.#"
//val s = ".##..\n.##.#\n.....\n#.##.\n..##."
val s = "#.#.#\n.....\n#.#.#\n.....\n#.#.#"

val g = SparseGrid.fromString(s, '.')
val rg = g.allPos.groupBy(_.y)
rg.keySet.max
val r0 = rg(0).toList
val pg0 = r0.combinations(2).toList
pg0.count{ case List(p1, p2) =>
  val d = p2.x - p1.x
  val dc = Pos(p1.x, p1.y + d)
  val rc = Pos(p2.x, p2.y + d)
  g.contains(dc) & g.contains(rc)
}
rg.removed(rg.keySet.max)
  .map(_._2.toList.combinations(2)
    .count{ case List(p1, p2) =>
      print(s"$p1 : $p2 : ")
      val d = p2.x - p1.x
      val (dc, rc) =
      if d > 0 then
        Pos(p1.x, p1.y + d) ->  Pos(p2.x, p2.y + d)
      else
        Pos(p1.x, p1.y - d) -> Pos(p2.x, p2.y - d)
      print(s"$dc : $rc : ")
      val res = g.contains(dc) & g.contains(rc)
      println(s"$res")
      res
  }).sum

//val sr = ".#...\n....#\n.....\n#....\n...#."
//val sr = "#...#\n.....\n.....\n.....\n#...#"
//val sr = "....#..\n.......\n#......\n.......\n......#\n.......\n..#...."
val sr = "#.###\n.##.#\n##.##\n.#.#.\n.##.#"

val g1 = SparseGrid.fromString(sr, '.')
val as = g1.allPos
val rg1 = as.groupBy(_.y)
val opt = rg1.removed(rg1.keySet.max)
val ps1 = opt(0)
val p1 = ps1.head
val d1 = g1.gridBox.ma.x - p1.x
val d2 = g1.gridBox.ma.y - p1.y
val ps = for
  i <- 1 to (d1 + 1 max d2 + 1)
  j <- 0 until i
yield List(p1, Pos(p1.x + i - j, p1.y + j), Pos(p1.x - j, p1.y + i - j), Pos(p1.x + i - 2*j, p1.y + i))
ps.count(_.forall(g1.contains))

p1
//val p2 = Pos(6,4)
val p2 = Pos(4,0)
val dd = p2 - p1
val p3 = p2 + dd.rotL
val p4 = p1 + dd.rotL

def isSquare(g: CharGrid, p1: Pos, p2: Pos): Boolean =
  val dd = p2 - p1
  val p3 = p2 + dd.rotL
  val p4 = p1 + dd.rotL
  g.contains(p3) && g.contains(p4)

isSquare(g1, p1, p2)
isSquare(g1, Pos(3,0), Pos(4,1))

opt.toList.map((_, ps) =>
  ps.toList.map(cur_p =>
    val rs = g1.allPos.toList.filter(p => p.y >= cur_p.y && p.x > cur_p.x)
    /*cur_p -> */rs.count(isSquare(g1,cur_p,_))
  ).sum
).sum