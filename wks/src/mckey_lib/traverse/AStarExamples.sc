import mckey_lib.traverse.AStar

val aStarExamples = {
case class Cell(x: Int, y: Int)

val width = 5
val height = 4
val walls = Set(Cell(1, 1), Cell(2, 1), Cell(3, 1))
val start = Cell(0, 0)
val target = Cell(4, 3)

def neighbors(cell: Cell): Iterable[(Cell, Int)] =
  val candidates = List(
    Cell(cell.x + 1, cell.y),
    Cell(cell.x - 1, cell.y),
    Cell(cell.x, cell.y + 1),
    Cell(cell.x, cell.y - 1)
  )

  candidates
    .filter(next =>
      next.x >= 0 && next.x < width &&
        next.y >= 0 && next.y < height &&
        !walls.contains(next)
    )
    .map(_ -> 1)

def manhattan(from: Cell, to: Cell): Int =
  (from.x - to.x).abs + (from.y - to.y).abs

val aStar = AStar(start, target, neighbors, manhattan)

println(s"Target and cost: ${aStar.search}")
println(s"Path around walls: ${aStar.findPath}")
println(s"Path with cumulative costs: ${aStar.findPathWithCost}")
}
