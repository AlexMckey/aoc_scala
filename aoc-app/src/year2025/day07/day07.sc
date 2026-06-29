import mckey_lib.collection.sumToMap
import mckey_lib.geometry.grid.*
import mckey_lib.grid.CharGrid

val sample =
  """.......S.......
    |...............
    |.......^.......
    |...............
    |......^.^......
    |...............
    |.....^.^.^.....
    |...............
    |....^.^...^....
    |...............
    |...^.^...^.^...
    |...............
    |..^...^.....^..
    |...............
    |.^.^.^.^.^...^.
    |...............""".stripMargin

val grid = CharGrid.fromString(sample)

val cellOffsets = Map(
  'S' -> Seq(Dir.S),
  '.' -> Seq(Dir.S),
  '^' -> Seq(Dir.E, Dir.W),
)

val start = grid.posOf('S').get
val splitters = grid.allPosOf('^').toSet

case class Beam(pos: Pos, dir: Dir)

def countSplits(beams: Set[Beam], count: Int = 0): Int =
  if !beams.forall(beam => grid.contains(beam.pos)) then count
  else
    val next = beams.map(beam => beam.copy(pos = beam.pos.toDir(beam.dir, 2)))
    val split = next.map(_.pos).intersect(splitters)
    val splitBeams = split.flatMap: pos =>
      Set(Beam(pos + Dir.E, Dir.S), Beam(pos + Dir.W, Dir.S))
    countSplits(next.filterNot(beam => split.contains(beam.pos)) ++ splitBeams, count + split.size)

def countTimelines: Long =
  def helper(y: Int, xs: Map[Int, Long]): Long =
    if y >= grid.height then xs.values.sum
    else
      val next =
        (for
          (x, count) <- xs.iterator
          pos = Pos(x, y)
          offset <- cellOffsets(grid(pos))
        yield (pos + offset).x -> count)
          .sumToMap(identity)

      helper(y + 1, next)

  helper(0, Map(start.x -> 1L))

countSplits(Set(Beam(start, Dir.S)))
countTimelines
