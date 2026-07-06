package year2024.day09alt

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumMap
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

import scala.annotation.tailrec

case class Segment(from: Int, len: Int, id: Int = -1):
  def isFree: Boolean = id < 0

  def checksum: Long =
    if isFree then 0L
    else id.toLong * len * (2L * from + len - 1) / 2

type Input = (free: List[Segment], files: List[Segment])

given Parser[Input] = input =>
  val segments =
    input.trim
      .map(_.asDigit)
      .zipWithIndex
      .foldLeft(List.empty[Segment] -> 0):
        case ((acc, pos), (len, idx)) =>
          val segment =
            if idx % 2 == 0 then Segment(pos, len, idx / 2)
            else Segment(pos, len)
          (segment +: acc) -> (pos + len)
      ._1

  val (free, files) = segments.partition(_.isFree)
  (free.reverse, files).toRight

object Day09 extends Year2024Day[Input](9, "Disk Fragmenter", "segments"):

  private val sampleInput = "2333133121414131402"

  def dense(free: List[Segment], files: List[Segment]): List[Segment] =
    @tailrec
    def rec(
        free: List[Segment],
        files: List[Segment],
        moved: List[Segment] = List.empty
    ): List[Segment] =
      free.headOption -> files.headOption match
        case (None, _) =>
          files ++ moved
        case (_, None) =>
          moved
        case (Some(Segment(freeStart, _, _)), Some(Segment(fileStart, _, _))) if freeStart > fileStart =>
          files ++ moved
        case (Some(Segment(freeStart, freeLen, _)), Some(Segment(_, fileLen, id))) if freeLen == fileLen =>
          rec(free.tail, files.tail, Segment(freeStart, fileLen, id) +: moved)
        case (Some(Segment(freeStart, freeLen, _)), Some(Segment(_, fileLen, id))) if freeLen > fileLen =>
          rec(Segment(freeStart + fileLen, freeLen - fileLen) +: free.tail, files.tail, Segment(freeStart, fileLen, id) +: moved)
        case (Some(Segment(freeStart, freeLen, _)), Some(Segment(fileStart, fileLen, id))) =>
          rec(free.tail, Segment(fileStart, fileLen - freeLen, id) +: files.tail, Segment(freeStart, freeLen, id) +: moved)

    rec(free, files)

  def sparse(free: List[Segment], files: List[Segment]): List[Segment] =
    @tailrec
    def rec(
        free: List[Segment],
        files: List[Segment],
        moved: List[Segment] = List.empty
    ): List[Segment] =
      if free.isEmpty then files ++ moved
      else
        val freeSegment = free.head
        files.find(file => file.len <= freeSegment.len && file.from > freeSegment.from) match
          case None =>
            rec(free.tail, files, moved)
          case Some(file) if file.len == freeSegment.len =>
            rec(free.tail, files.filterNot(_ == file), Segment(freeSegment.from, file.len, file.id) +: moved)
          case Some(file) =>
            rec(
              Segment(freeSegment.from + file.len, freeSegment.len - file.len) +: free.tail,
              files.filterNot(_ == file),
              Segment(freeSegment.from, file.len, file.id) +: moved
            )

    rec(free, files)

  private def checksum(segments: List[Segment]): Long =
    segments.sumMap(_.checksum)

  override def part1(input: Input): EResult =
    checksum(dense(input.free, input.files)).toRight

  override def part2(input: Input): EResult =
    checksum(sparse(input.free, input.files)).toRight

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

//Year 2024 Day 09 segments: Disk Fragmenter
//   === TEST: Sample ===
// [V] Part 1: 1928
// [V] Part 2: 2858
//
//=== Running on Real Data ===
//Year 2024 Day 09 segments: Disk Fragmenter
//     Parse : [ 44.8ms |    4,00MB ]
// [V] Part 1: [ 13.9ms |    2,22MB ] -> 6448989155953
// [V] Part 2: [ 460.ms |    5,90MB ] -> 6476642796832
