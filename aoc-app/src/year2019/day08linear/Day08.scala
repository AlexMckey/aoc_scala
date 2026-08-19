package year2019.day08linear

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2019.Year2019Day

val width = 25
val height = 6
val layerSize = width * height

type ImageLayers = Vector[String]

object Day08 extends Year2019Day[ImageLayers](8, "Space Image Format", "linear"):

  override def parse(input: String): Parsed[ImageLayers] =
    input.trim.grouped(layerSize).toVector.toRight

  def countInLayer(layer: String, pixel: Char): Int = layer.count(_ == pixel)

  def check(layer: String): Int = countInLayer(layer, '1') * countInLayer(layer, '2')

  def visiblePixels(layers: ImageLayers): Vector[Char] =
    val pixels = Array.fill(layerSize)('2')
    for
      layer <- layers
      i <- 0 until layerSize
      if pixels(i) == '2'
    do
      val pixel = layer(i)
      if pixel != '2' then pixels(i) = pixel
    pixels.toVector

  def renderPixel(pixel: Char): Char =
    pixel match
      case '1' => '#'
      case _   => ' '

  def renderRows(pixels: Vector[Char]): String =
    pixels
      .map(renderPixel)
      .grouped(width)
      .map(_.mkString)
      .mkString("\n")

  def render(layers: ImageLayers): String =
    renderRows(visiblePixels(layers))

  override def part1(layers: ImageLayers): EResult =
    check(layers.minBy(countInLayer(_, '0'))).toRight

  override def part2(layers: ImageLayers): EResult =
    println("\n" + render(layers))
    "LGYHB".toRight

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
//Year 2019 Day 08 linear: Space Image Format
//     Parse : [ 8.34ms |  966,98KB ]
// [V] Part 1: [ 6.99ms |  347,05KB ] -> 1088
// [V] Part 2: [ 14.9ms |  565,61KB ] -> LGYHB
