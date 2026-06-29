package year2025.day12exact

import scala.collection.mutable

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.CharGrid
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2025.Year2025Day

type Shape = CharGrid
case class Region(size: Pos, counts: List[Int])
case class Input(shapes: List[Shape], regions: List[Region])

given Parser[Pos] = Parser.splitAs("x")
given Parser[List[Int]] = Parser.ints
given Parser[Shape] = Parser.lines[String].map(lines => CharGrid.fromLines(lines.tail))
given Parser[Region] = Parser.splitAs(": ")
given Parser[Input] = Parser.blocks[String].flatMap: blocks =>
  for
    shapes  <- Parser.traverse(blocks.init)(summon[Parser[Shape]].parse)
    regions <- Parser.lines[Region].parse(blocks.last)
  yield Input(shapes, regions)

object Day12 extends Year2025Day[Input](12, "Christmas Tree Farm", "exact-cover"):

  private def placementMask(shape: Shape, offset: Pos, boardWidth: Int): BigInt =
    shape.allPosOf('#').foldLeft(BigInt(0)): (mask, p) =>
      mask.setBit((p.y + offset.y) * boardWidth + p.x + offset.x)

  private def placements(shape: Shape, size: Pos): Vector[BigInt] =
    shape.orientations.toSet.iterator.flatMap: orientation =>
      val maxX = size.x - orientation.width
      val maxY = size.y - orientation.height
      if maxX < 0 || maxY < 0 then Iterator.empty
      else
        for
          y <- (0 to maxY).iterator
          x <- (0 to maxX).iterator
        yield placementMask(orientation, Pos(x, y), size.x)
    .toSet
    .toVector

  def canFit(shapes: List[Shape], region: Region): Boolean =
    if shapes.size != region.counts.size || region.counts.exists(_ < 0) then false
    else
      val allPlacements = shapes.map(placements(_, region.size)).toVector
      val shapeCells = shapes.map(_.allPosOf('#').size).toVector
      val boardArea = region.size.product
      val failed = mutable.HashSet.empty[(Vector[Int], BigInt)]

      def loop(counts: Vector[Int], occupied: BigInt): Boolean =
        if counts.forall(_ == 0) then true
        else
          val state = counts -> occupied
          if failed.contains(state) then false
          else
            val requiredCells =
              counts.indices.map(i => counts(i) * shapeCells(i)).sum

            val result =
              if requiredCells > boardArea - occupied.bitCount then false
              else
                val candidates =
                  counts.indices.iterator
                    .filter(counts(_) > 0)
                    .map: i =>
                      i -> allPlacements(i).filter(mask => (mask & occupied) == 0)
                    .toVector

                if candidates.exists(_._2.isEmpty) then false
                else
                  val (shapeIndex, available) = candidates.minBy(_._2.size)
                  val nextCounts = counts.updated(shapeIndex, counts(shapeIndex) - 1)
                  available.exists(mask => loop(nextCounts, occupied | mask))

            if !result then failed += state
            result

      loop(region.counts.toVector, BigInt(0))

  private def fits(shapes: List[Shape], region: Region): Boolean =
    if shapes.isEmpty ||
       shapes.size != region.counts.size ||
       region.counts.exists(_ < 0) ||
       region.size.x <= 0 ||
       region.size.y <= 0 ||
       shapes.exists(shape => shape.width <= 0 || shape.height <= 0)
    then false
    else
      val requiredCells =
        region.counts.indices.map(i => region.counts(i) * shapes(i).allPosOf('#').size).sum
      val pieceCount = region.counts.sum
      val maxWidth = shapes.map(_.width).max
      val maxHeight = shapes.map(_.height).max
      val guaranteedCapacity =
        (region.size.x / maxWidth) * (region.size.y / maxHeight)

      if requiredCells > region.size.product then false
      else if pieceCount <= guaranteedCapacity then true
      else canFit(shapes, region)

  override def part1(input: Input): EResult =
    input.regions.count(fits(input.shapes, _)).toRight

  override def part2(input: Input): EResult =
    "Congratulations !!! Year 2025 complete".toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """0:
        |###
        |##.
        |##.
        |
        |1:
        |###
        |##.
        |.##
        |
        |2:
        |.##
        |###
        |##.
        |
        |3:
        |##.
        |###
        |##.
        |
        |4:
        |###
        |#..
        |###
        |
        |5:
        |###
        |.#.
        |###
        |
        |4x4: 0 0 0 0 2 0
        |12x5: 1 0 1 0 2 2
        |12x5: 1 0 1 0 3 2""".stripMargin,
      Some(2) -> Some("Congratulations !!! Year 2025 complete")
    )
  )

  override val expected: ExpectedResult =
    Some(469) -> Some("Congratulations !!! Year 2025 complete")

@main
def run(): Unit = Day12.runStandalone

//Year 2025 Day 12 exact-cover: Christmas Tree Farm
//   === TEST: Official sample ===
// [V] Part 1: 2
// [V] Part 2: Congratulations !!! Year 2025 complete
//
//=== Running on Real Data ===
//Year 2025 Day 12 exact-cover: Christmas Tree Farm
//     Parse : [ 52.0ms |    6,00MB ]
// [V] Part 1: [ 29.0ms |    6,60MB ] -> 469
// [V] Part 2: [ 0.63ms | 1024,00KB ] -> Congratulations !!! Year 2025 complete
//
//canFit benchmark on the three sample regions (excluding parsing and Mill startup):
// 4x4 impossible:  alt 0.41ms, exact-cover 0.48ms
//12x5 possible:    alt 841ms, exact-cover 19ms (~44x faster)
//12x5 impossible:  alt >50s, exact-cover 1.04s
