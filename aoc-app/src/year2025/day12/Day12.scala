package year2025.day12

import mckey_lib.geometry.grid.{Box, Pos}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.parser.Parser
import mckey_lib.grid.CharGrid
import year2025.Year2025Day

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

object Day12 extends Year2025Day[Input](12, "Christmas Tree Farm"):

  def isSimpleFit(shapes: List[Shape])(region: Region): Either[String, Boolean] =
    def calcBounds(sizes: List[Int], counts: List[Int]): Int =
      sizes.zip(counts).map(_ * _).sum
    val regionArea = Box(Pos(1,1), region.size).size
    val shapeSizes = shapes.map(_.count(_ == '#'))
    val shapeAreas = shapes.map(_.area)
    val fittedArea = Box(Pos(1, 1), region.size).size
    val areaLowerBound = calcBounds(shapeSizes, region.shapeCounts)
    val areaUpperBound = calcBounds(shapeAreas, region.shapeCounts)
    if (areaUpperBound <= regionArea)
      Right(true)
    else if (areaLowerBound > regionArea)
      Right(false)
    else
      Left("undecidable by sanity check")

  override def part1(input: Input): EResult =
    input.regions.map(isSimpleFit(input.shapes)).count {
      case Right(b) => b
      case _ => false
    }.toRight

  override def part2(input: Input): EResult =
    "Congratulations !!! Year 2025 complete".toRight

  override val expected: ExpectedResult = Some(469) -> Some("Congratulations !!! Year 2025 complete")

@main def run(): Unit = Day12.runStandalone

//=== Running on Real Data ===
//Year 2025 Day 12: Christmas Tree Farm
//     Parse : [ 98.9ms |    7,40MB ]
// [V] Part 1: [ 52.5ms |    2,09MB ] -> 469
// [V] Part 2: [ 0.72ms |  113,24KB ] -> Congratulations !!! Year 2025 complete
