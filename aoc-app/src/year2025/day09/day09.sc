import mckey_lib.collection.findMapOpt
import mckey_lib.geometry.grid.{Box, Pos}
import mckey_lib.parser.Parser

val sample =
  """7,1
    |11,1
    |11,7
    |9,7
    |9,5
    |2,5
    |2,3
    |7,3""".stripMargin

val corners = Parser.nonEmptyLines[Pos].parse(sample).toOption.get

case class Rect(a: Pos, b: Pos):
  private val min = a min b
  private val max = a max b

  def area: Long = Box.normalized(a, b).area

  def intersects(other: Rect): Boolean =
    min.x < other.max.x &&
      max.x > other.min.x &&
      min.y < other.max.y &&
      max.y > other.min.y

def rectangles(points: List[Pos]): Iterator[Rect] =
  points.combinations(2).collect:
    case List(a, b) => Rect(a, b)

val part1 = rectangles(corners).map(_.area).max
assert(part1 == 50)

val closed = corners :+ corners.head
val edges = closed.zip(closed.tail).map(Rect.apply).toVector
val part2 =
  rectangles(corners)
    .toVector
    .sortBy(rect => -rect.area)
    .findMapOpt: rect =>
      Option.when(!edges.exists(_.intersects(rect)))(rect.area)
    .get

assert(part2 == 24)
