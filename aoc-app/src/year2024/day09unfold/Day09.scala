package year2024.day09unfold

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

private final case class Extent(id: Long, pos: Int, len: Int):
  def value: Long =
    id * (pos.toLong * len + len.toLong * (len - 1) / 2)

  def inBlank(extent: Extent): Extent =
    copy(pos = extent.pos, len = len min extent.len)

  def dropLeft(n: Int): Extent =
    copy(pos = pos + n, len = len - n)

  def dropRight(n: Int): Extent =
    copy(len = len - n)

type Input = (files: Vector[Extent], blanks: Vector[Extent])

given Parser[Input] = input =>
  input.trim.toVector
    .foldLeft((true, 0, 0, (Vector.empty[Extent], Vector.empty[Extent]))):
      case ((true, index, pos, (files, blanks)), char) =>
        val len = char.asDigit
        (false, index, pos + len, (Extent(index.toLong, pos, len) +: files, blanks))
      case ((false, index, pos, (files, blanks)), char) =>
        val len = char.asDigit
        (true, index + 1, pos + len, (files, blanks :+ Extent(index.toLong, pos, len)))
    ._4
    .toRight

object Day09 extends Year2024Day[Input](9, "Disk Fragmenter", "unfold"):

  private val sampleInput = "2333133121414131402"

  private def denseChecksum(input: Input): Long =
    Iterator
      .unfold(input):
        case (file +: files, blank +: blanks) if blank.pos < file.pos =>
          if blank.len == file.len then Some(file.inBlank(blank), (files, blanks))
          else if blank.len < file.len then Some(file.inBlank(blank), (file.dropRight(blank.len) +: files, blanks))
          else Some(file.inBlank(blank), (files, blank.dropLeft(file.len) +: blanks))
        case (file +: files, blanks) =>
          Some(file, (files, blanks))
        case _ =>
          None
      .sumMap(_.value)

  private def sparseChecksum(input: Input): Long =
    Iterator
      .unfold(input):
        case (file +: files, blanks) =>
          blanks.span(blank => blank.pos >= file.pos || blank.len < file.len) match
            case (pre, blank +: post) =>
              val insert =
                if file.len == blank.len then Vector.empty
                else Vector(blank.dropLeft(file.len))
              Some(file.inBlank(blank), (files, pre ++ insert ++ post))
            case _ =>
              Some(file, (files, blanks))
        case _ =>
          None
      .sumMap(_.value)

  override def part1(input: Input): EResult =
    denseChecksum(input).toRight

  override def part2(input: Input): EResult =
    sparseChecksum(input).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Sample",
      sampleInput,
      Some(1928L) -> Some(2858L)
    )
  )

  override val expected: ExpectedResult =
    Some(6448989155953L) -> Some(6476642796832L)

@main def run(): Unit = Day09.runStandalone

//Year 2024 Day 09 unfold: Disk Fragmenter
//   === TEST: Sample ===
// [V] Part 1: 1928
// [V] Part 2: 2858
//
//=== Running on Real Data ===
//Year 2024 Day 09 unfold: Disk Fragmenter
//     Parse : [ 297.ms |    5,30MB ]
// [V] Part 1: [ 29.1ms |  203,72KB ] -> 6448989155953
// [V] Part 2: [  5.71s |    7,05MB ] -> 6476642796832
