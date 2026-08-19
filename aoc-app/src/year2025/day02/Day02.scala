package year2025.day02

import year2025.Year2025Day
import mckey_lib.aoc.*
import mckey_lib.syntax.*

/** One gift-ID range: `11-22`. */
@fmt("{from}-{to}")
case class IdRange(from: Long, to: Long) derives Parse:
  def contains(id: Long): Boolean = id >= from && id <= to

  def leftHalf: Long =
    val s = from.toString
    val ls = s.substring(0, s.length / 2)
    ls.toLongOption.getOrElse(0L)

  def takePart1InvalidIds: Iterator[Long] =
    Iterator
      .iterate(leftHalf)(_ + 1)
      .map(num => s"$num$num".toLong)
      .takeWhile(_ <= to)
      .filter(_ >= from)

@fmt("{ranges:,}")
case class Input(ranges: List[IdRange]) derives Parse

object Day02 extends Year2025Day[Input](2, "Gift Shop"):

  def genAllInvalidIds(maxLen: Int = 10): IndexedSeq[Long] =
    for
      i <- 1 to 99_999
      d = i.toString.length
      j <- 2 to maxLen / d
      s = i.toString * j
      if s.length <= maxLen
    yield s.toLong

  val allInvalidIds: Seq[Long] = genAllInvalidIds().distinct

  override def part1(data: Input): EResult =
    data.ranges.flatMap(_.takePart1InvalidIds).sum.toRight

  override def part2(data: Input): EResult =
    allInvalidIds.filter(id => data.ranges.exists(_.contains(id))).sum.toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1",
      "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124",
      Some(1227775554L) -> Some(4174379265L)
    )
  )

  override val expected: ExpectedResult = Some(30323879646L) -> Some(43872163557L)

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
