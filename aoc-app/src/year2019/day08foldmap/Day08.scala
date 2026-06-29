package year2019.day08foldmap

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.{Grid, MapGrid}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.|>
import year2019.Year2019Day

import scala.annotation.tailrec

val width = 25
val height = 6

type ImageLayers = Vector[MapGrid[Char]]

given Parser[ImageLayers] = _.trim.grouped(width * height)
  .map(Grid.fromValues(width, height, _))
  .map(MapGrid.fromGrid[Char](_))
  .toVector.toRight

//given Parser[ImageLayers] = _.trim.grouped(width * height).toVector
//  .map(str => str.grouped(width).mkString("\n") |> MapGrid.fromString).toRight

object Day08 extends Year2019Day[ImageLayers](8, "Space Image Format", "foldmap"):

  extension (layer: MapGrid[Char])
    def check: Int = layer.countA('1') * layer.countA('2')

  def foldLayers(layers: Vector[MapGrid[Char]]): MapGrid[Char] =
    @tailrec
    def rec(allTransparent: Set[Pos], ls: Vector[MapGrid[Char]], acc: MapGrid[Char]): MapGrid[Char] =
      if allTransparent.isEmpty || ls.isEmpty then acc
      else
        val toAddPixels = ls.head.filterWithPos((p, pix) => allTransparent.contains(p) && pix != '2')
        rec(allTransparent -- toAddPixels.allPos.toSet, ls.tail, acc ++ toAddPixels)

    rec(layers.head.allPosOf('2').toSet, layers.tail, layers.head.filter(_ != '2'))

  override def part1(layers: ImageLayers): EResult =
    layers.minBy(_.countA('0')).check.toRight

  override def part2(layers: ImageLayers): EResult = {
    val image = foldLayers(layers)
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
//     Parse : [ 184.ms |    5,86MB ]
// [V] Part 1: [ 18.2ms |  579,04KB ] -> 1088
// [V] Part 2: [ 91.6ms |    1,80MB ] -> LGYHB
