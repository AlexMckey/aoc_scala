package year2025.day02

import year2025.Year2025Day
import aoc_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import TestCase.RealCase
import aoc_lib.impl.EitherOps.toRight
import aoc_lib.parser.Parser

import scala.collection.immutable.NumericRange

type DataType = List[NumericRange.Inclusive[Long]]
given idr: Parser[NumericRange.Inclusive[Long]] = Parser.splitAs[(Long, Long)]("-").map(_.to(_))
given given_read: Parser[DataType] = Parser.splitSeq(",")

object Day02 extends Year2025Day[DataType](2, "Gift Shop"):

  extension (r: NumericRange[Long])
    def leftHalf: Long =
      val s = r.start.toString
      val ls = s.substring(0, s.length / 2)
      ls.toLongOption.getOrElse(0L)

    def takePart1InvalidIds: Iterator[Long] =
      Iterator.iterate(leftHalf)(_ + 1)
        .map(num => s"$num$num".toLong)
        .takeWhile(_ <= r.end)
        .filter(_ >= r.start)

  def genAllInvalidIds(maxLen: Int = 10): IndexedSeq[Long] =
    for
      i <- 1 to 99_999
      d = i.toString.length
      j <- 2 to maxLen / d
      s = i.toString * j
      if s.length <= maxLen
    yield s.toLong

  val allInvalidIds: Seq[Long] = genAllInvalidIds().distinct
  
  override def part1(ranges: DataType): EResult =
    ranges.flatMap(_.takePart1InvalidIds).sum.toRight

  override def part2(ranges: DataType): EResult =
    allInvalidIds.filter(id => ranges.exists(_.contains(id))).sum.toRight

  override val Tests: List[TestCase] = List(
    TestCase("Test1", "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124", Some(1227775554L) -> Some(4174379265L))
  )

  override val Expected: ExpectedResult = Some(30323879646L) -> Some(43872163557L)

@main def run(): Unit = Day02.runStandalone

//Year 2025 Day 02: Gift Shop
//   === TEST: Test1 ===   
// [V] Part 1: 1227775554
// [V] Part 2: 4174379265
//
//=== Running on Real Data ===
//Year 2025 Day 02: Gift Shop
//     Parse : [ 10.0ms |  735,15KB ]
// [V] Part 1: [ 3.39ms |  653,48KB ] -> 30323879646
// [V] Part 2: [ 79.0ms |   15,97MB ] -> 43872163557
