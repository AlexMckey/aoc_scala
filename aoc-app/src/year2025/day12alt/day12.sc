import mckey_lib.grid.CharGrid
import mckey_lib.geometry.grid.Pos
import mckey_lib.parser.Parser
import mckey_lib.collection.{fornone, sumMap}
import mckey_lib.collection.countA

type Shape = CharGrid
case class Region(size: Pos, counts: List[Int])
type Input = (shapes: List[Shape], regions: List[Region])

given sizeP: Parser[Pos] = Parser.splitAs("x")
given countShapesP: Parser[List[Int]] = Parser.ints
given shapeP: Parser[Shape] = Parser.lines[String].map(lines => CharGrid.fromLines(lines.tail))
given regionP: Parser[Region] = Parser.splitAs(": ")
given inputP: Parser[Input] = Parser.blocks[String].flatMap: blocks =>
  for
    shapes  <- Parser.traverse(blocks.init)(shapeP.parse)
    regions <- Parser.lines[Region].parse(blocks.last)
  yield (shapes, regions)

val s = "0:\n###\n##.\n##.\n\n1:\n###\n##.\n.##\n\n2:\n.##\n###\n##.\n\n3:\n##.\n###\n##.\n\n4:\n###\n#..\n###\n\n5:\n###\n.#.\n###\n\n4x4: 0 0 0 0 2 0\n12x5: 1 0 1 0 2 2\n12x5: 1 0 1 0 3 2"

val Right((shapes, regions)) = inputP.parse(s)

def canFit(shapes: List[Shape], size: Pos, counts: List[Int]): Boolean =
  val transformations = shapes.map: p =>
    p.orientations
      .map(shape => shape -> shape.allPosOf('#').toSet)
      .toSet
      .toVector

  def loop(counts: List[Int], board: Set[Pos]): Boolean =
    val shapeIndex = counts.indexWhere(_ > 0)
    if shapeIndex < 0 then true
    else
      transformations(shapeIndex).exists: (shape, occupied) =>
        val maxX = size.x - shape.width
        val maxY = size.y - shape.height
        maxX >= 0 && maxY >= 0 &&
          (for
            y <- (0 to maxY).iterator
            x <- (0 to maxX).iterator
            offset = Pos(x, y)
            translated = occupied.map(_ + offset)
            if translated.fornone(board)
          yield loop(
            counts.updated(shapeIndex, counts(shapeIndex) - 1),
            board ++ translated
          )).exists(identity)

  shapes.size == counts.size &&
    shapes.nonEmpty &&
    shapes.forall(shape => shape.width > 0 && shape.height > 0) &&
    counts.forall(_ >= 0) &&
    size.x > 0 &&
    size.y > 0 &&
    loop(counts, Set.empty)

val res = regions.count: region =>
  if shapes.isEmpty ||
     shapes.size != region.counts.size ||
     shapes.exists(shape => shape.width <= 0 || shape.height <= 0) ||
     region.counts.exists(_ < 0)
  then false
  else
    val blocks = region.counts.zipWithIndex.sumMap: (count, i) =>
      count * shapes(i).values.countA('#')
    val maxWidth = shapes.map(_.width).max
    val maxHeight = shapes.map(_.height).max
    val guaranteedCapacity =
      (region.size.x / maxWidth) * (region.size.y / maxHeight)

    if blocks > region.size.product then false
    else if region.counts.sum <= guaranteedCapacity then true
    else canFit(shapes, region.size, region.counts)
