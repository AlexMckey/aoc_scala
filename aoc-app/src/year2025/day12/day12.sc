import mckey_lib.grid.{CharGrid, Grid}
import mckey_lib.grid.*
import mckey_lib.geometry.grid.Pos
import mckey_lib.geometry.grid.Box
import mckey_lib.TupleOps.map1
import mckey_lib.parser.Parser

type Shape = CharGrid
case class Region(size: Pos, shapeCounts: List[Int])
case class Input(shapes: List[Shape], regions: List[Region])

given sizeP: Parser[Pos] = Parser.splitAs("x")
given countShapesP: Parser[List[Int]] = Parser.ints
given shapeP: Parser[Shape] = Parser.lines[String].map(lines => CharGrid.fromLines(lines.tail))
given regionP: Parser[Region] = Parser.splitAs(": ")
given inputP: Parser[Input] = Parser.blocks[String].flatMap: blocks =>
  for
    shapes  <- Parser.traverse(blocks.init)(shapeP.parse)
    regions <- Parser.lines[Region].parse(blocks.last)
  yield Input(shapes, regions)

val s = "0:\n###\n##.\n##.\n\n1:\n###\n##.\n.##\n\n2:\n.##\n###\n##.\n\n3:\n##.\n###\n##.\n\n4:\n###\n#..\n###\n\n5:\n###\n.#.\n###\n\n4x4: 0 0 0 0 2 0\n12x5: 1 0 1 0 2 2\n12x5: 1 0 1 0 3 2"

val Right(is) = inputP.parse(s)

val r1 = is.regions(0)
val b1 = Box(Pos(1,1), r1.size)
val b2 = Box(Pos(1,1), is.regions(1).size)
val boxArea = b1.size
val shapeSizes = is.shapes.map(_.count(_ == '#'))
val shapeAreas = is.shapes.map(_.area)
def calcBounds(sizes: List[Int], counts: List[Int]): Int =
  sizes.zip(counts).map(_ * _).sum
val areaLowerBound = calcBounds(shapeSizes, r1.shapeCounts)
val areaUpperBound = calcBounds(shapeAreas, r1.shapeCounts)

def isSimpleFit(shapes: List[Shape])(region: Region): Boolean =
  def calcBounds(sizes: List[Int], counts: List[Int]): Int =
    sizes.zip(counts).map(_ * _).sum
  val fittedArea = Box(Pos(1, 1), region.size).size
  val areaLowerBound = calcBounds(shapeSizes, region.shapeCounts)
  val areaUpperBound = calcBounds(shapeAreas, region.shapeCounts)
  if (areaUpperBound <= boxArea)
    true
  else if (areaLowerBound > boxArea)
    false
  else
    throw IllegalArgumentException("undecidable by sanity check")

//is.regions.map(isSimpleFit(is.shapes))

val maxShapeSize = Pos(is.shapes.map(_.width).max, is.shapes.map(_.height).max)

val s1 = is.shapes(0)
s1.orientations.map(_.asString + "\n").foreach(println)

Box(r1.size - maxShapeSize)
Box(is.regions(1).size - maxShapeSize)

def isNaiveFit(shapes: List[Shape])(region: Region): Boolean =
  val maxShapeSize = Pos(is.shapes.map(_.width).max, is.shapes.map(_.height).max)
  val shapeOrientationBox: Box.NonEmpty = Box.unsafe(Pos.Zero, region.size - maxShapeSize) // assuming all shappes of same size

  val shapeOrientations = shapes.map(_.orientations.toSet)

  def helper(grid: CharGrid, shapeCounts: Seq[Int], poss: List[Pos], depth: Int): Boolean =
    val indent = " " * depth
    println(s"$indent: $shapeCounts")
    val s = "\n" + grid.asString
    println(s.replaceAll("\n","\n" + indent))
    val shapeI = shapeCounts.indexWhere(_ > 0)
    if (shapeI < 0)
      true // nothing more to fit
    else {
      if (poss.isEmpty)
        false
      else {
        val pos = poss.head
        print(s"$indent $pos")
        val todo = region.size.x * region.size.y - pos.x * region.size.y
          - pos.y - (if pos.x == shapeOrientationBox.width then pos.y * 2 else 0)
          val areaLowerBound = // only counting the #-s in shapes
            shapes
            .map(_.count(_ == '#'))
            .lazyZip(shapeCounts)
            .map(_ * _)
            .sum
        if (areaLowerBound > todo) {
          println("bounded")
          false
        } else {
          println()
          val newPoss = poss.tail
          (for {
            ((shapeO, count), shapeI) <- shapeOrientations.lazyZip(shapeCounts).zipWithIndex
            if count > 0
            newShapeCounts = shapeCounts.updated(shapeI, count - 1)
            shapeOrientation <- shapeO.iterator
            shapeOrientationSize = shapeOrientation.dimensions
            shapeOrientationBox2 = Box.unsafe(Pos.Zero, shapeOrientationSize - Pos(1, 1))
            if shapeOrientationBox2.iterator.forall(p => !(shapeOrientation.get(p).contains('#') && grid.get(pos + p).contains('#')))
            newGrid = shapeOrientationBox2.iterator.foldLeft(grid): (newGrid, p) =>
              newGrid.updatedIfContains(
                pos + p,
                if newGrid.get(pos + p).contains('#') || shapeOrientation.get(p).contains('#') then '#' else '.'
              )
          } yield helper(newGrid, newShapeCounts, newPoss, depth + 1)).exists(identity) ||
            Box.unsafe(Pos.Zero, Pos(2, 2)).iterator.exists(p => grid.get(pos + p).contains('#')) && helper(grid, shapeCounts, newPoss, depth + 1) // or don't place anything here
        }
      }
    }

  val initialGrid: CharGrid = Grid.fill(region.size)('.')
  helper(initialGrid, region.shapeCounts, shapeOrientationBox.iterator.toList, 0)

is.regions.map(isNaiveFit(is.shapes))
