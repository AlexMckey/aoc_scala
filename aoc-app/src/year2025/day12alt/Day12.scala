package year2025.day12alt

import mckey_lib.grid.CharGrid
import mckey_lib.geometry.grid.Pos
import mckey_lib.parser.Parser
import mckey_lib.collection.{fornone, sumMap}
import mckey_lib.collection.countA
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import year2025.Year2025Day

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

object Day12 extends Year2025Day[Input](12, "Christmas Tree Farm", "alt"):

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

  override def part1(input: Input): EResult =
    val res = input.regions.count: region =>
      if input.shapes.isEmpty ||
         input.shapes.size != region.counts.size ||
         input.shapes.exists(shape => shape.width <= 0 || shape.height <= 0) ||
         region.counts.exists(_ < 0)
      then false
      else
        val blocks = region.counts.zipWithIndex.sumMap: (count, i) =>
          count * input.shapes(i).values.countA('#')
        val maxWidth = input.shapes.map(_.width).max
        val maxHeight = input.shapes.map(_.height).max
        val guaranteedCapacity =
          (region.size.x / maxWidth) * (region.size.y / maxHeight)

        if blocks > region.size.product then false
        else if region.counts.sum <= guaranteedCapacity then true
        else canFit(input.shapes, region.size, region.counts)
    res.toRight

  override def part2(input: Input): EResult =
    "Congratulations !!! Year 2025 complete".toRight

  override val expected: ExpectedResult = Some(469) -> Some("Congratulations !!! Year 2025 complete")

@main def run(): Unit = Day12.runStandalone

//=== Running on Real Data ===
//Year 2025 Day 12 alt: Christmas Tree Farm
//     Parse : [ 92.5ms |    7,46MB ]
// [V] Part 1: [ 55.1ms |    1,52MB ] -> 469
// [V] Part 2: [ 0.64ms |  140,63KB ] -> Congratulations !!! Year 2025 complete
