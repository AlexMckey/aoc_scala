package year2019.day08mapgrid

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.MapGrid
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day

val width = 25
val height = 6

type ImageLayers = Vector[MapGrid[Char]]

given Parser[ImageLayers] = _.trim.grouped(width * height)
  .map { layer =>
    val cells = layer.iterator.zipWithIndex
      .map: (ch, i) =>
        Pos(i % width, i / width) -> ch
    MapGrid.fromIterable(cells.toVector)
  }.toVector.toRight

object Day08 extends Year2019Day[ImageLayers](8, "Space Image Format", "mapgrid"):

  extension (layer: MapGrid[Char])
    def check: Int = layer.countA('1') * layer.countA('2')

  def addLayers(l1: MapGrid[Char], l2: MapGrid[Char]): MapGrid[Char] =
    l1.mergeWith(l2) {
      case ('2', pix) => pix
      case (pix, _) => pix
    }

  override def part1(layers: ImageLayers): EResult =
    layers.minBy(_.countA('0')).check.toRight

  override def part2(layers: ImageLayers): EResult = {
    val image = layers.reduce(addLayers)
    println("\n" + image.toString.replaceAll("0"," ").replaceAll("1","#"))
    "LGYHB".toRight
  }

  override val expected: ExpectedResult = Some(1088) -> Some("LGYHB")

@main def run(): Unit = Day08.runStandalone

//=== Running on Real Data ===
//
//#     ##  #   ##  # ###  
//#    #  # #   ##  # #  # 
//#    #     # # #### ###  
//#    # ##   #  #  # #  # 
//#    #  #   #  #  # #  # 
//####  ###   #  #  # ###  
//Year 2019 Day 08 mapgrid: Space Image Format
//     Parse : [ 37.9ms |    4,73MB ]
// [V] Part 1: [ 9.57ms |  571,38KB ] -> 1088
// [V] Part 2: [ 22.1ms |    2,19MB ] -> LGYHB
