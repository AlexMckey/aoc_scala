package year2025.day12

import mckey_lib.aoc.*
import mckey_lib.grids.*
import mckey_lib.syntax.*
import year2025.Year2025Day

type Shape = CharGrid
case class Region(size: Pos, shapeCounts: List[Int])
case class Input(shapes: List[Shape], regions: List[Region])

@fmt("{w}x{h}: {counts:hws}")
case class RawRegion(w: Int, h: Int, counts: List[Int]) derives Parse

object Day12 extends Year2025Day[Input](12, "Christmas Tree Farm"):

  private def parseShape(block: String): Shape =
    CharGrid.fromLines(block.linesIterator.filter(_.nonEmpty).toVector.tail)

  override def parse(input: String): Parsed[Input] =
    val blocks = input.split("\n\n").toList
    Input(
      blocks.init.map(parseShape),
      blocks.last.linesIterator.filter(_.nonEmpty).map: line =>
        val r = Parse.unsafe[RawRegion](line)
        Region(Pos(r.w, r.h), r.counts)
      .toList
    ).toRight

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
