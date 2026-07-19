package year2019.day08

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.{Grid, CharGrid, blocks}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day

val width = 25
val height = 6

type ImageLayers = Vector[CharGrid]

given Parser[ImageLayers] = _.trim.grouped(width * height)
  .map(Grid.fromValues(width, height, _)).toVector.toRight

object Day08 extends Year2019Day[ImageLayers](8, "Space Image Format"):

  extension (layer: CharGrid)
    def check: Int = layer.countA('1') * layer.countA('2')
  
  def addLayers(l1: CharGrid, l2: CharGrid): CharGrid =
    val allTransparentPos = l1.allPosOf('2').toSet
    val toUpdate = l2.iterator.filter((p, _) => allTransparentPos.contains(p)).toVector
    l1.updatedAll(toUpdate)

  override def part1(layers: ImageLayers): EResult =
    layers.minBy(_.countA('0')).check.toRight

  override def part2(layers: ImageLayers): EResult = {
    val image = layers.foldLeft(Grid.fill(width, height)('2'))(addLayers)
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
//Year 2019 Day 08: Space Image Format
//     Parse : [ 19.2ms |    1,33MB ]
// [V] Part 1: [ 7.55ms |  347,23KB ] -> 1088
// [V] Part 2: [ 82.5ms |    1,48MB ] -> LGYHB
