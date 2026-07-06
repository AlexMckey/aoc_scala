package year2024.day09

import year2024.Year2024Day
import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser

import scala.annotation.tailrec

enum FS(len: Int):
  case File(id: Int, len: Int) extends FS(len)
  case Free(len: Int) extends FS(len)

import FS.*

type Input = List[FS]

given Parser[Input] = _.trim
  .map(_.asDigit)
  .grouped(2)
  .zipWithIndex
  .flatMap:
    case (Seq(file, free), id) => List(File(id, file), Free(free))
    case (Seq(file), id)       => List(File(id, file))
    case _                     => Nil
  .toList
  .toRight

object Day09 extends Year2024Day[Input](9, "Disk Fragmenter"):

  private val sampleInput = "2333133121414131402"

  def denseCompact(fs: List[FS]): List[FS] =
    @tailrec
    def rec(curfs: List[FS], acc: List[FS] = List.empty): List[FS] =
      curfs match
        case Nil | Free(_) :: Nil =>
          acc
        case (file @ File(_, _)) +: tail =>
          rec(tail, file +: acc)
        case (init @ Free(_) +: _) :+ Free(_) =>
          rec(init, acc)
        case Free(s) +: middle :+ (file @ File(_, l)) if s == l =>
          rec(middle, file +: acc)
        case Free(s) +: middle :+ (file @ File(_, l)) if s > l =>
          rec(Free(s - l) +: middle, file +: acc)
        case Free(s) +: middle :+ File(id, l) if s < l =>
          rec(middle :+ File(id, l - s), File(id, s) +: acc)
        case _ =>
          acc

    rec(fs).reverse

  def sparseCompact(fs: List[FS]): List[FS] =
    @tailrec
    def rec(curfs: List[FS], acc: List[FS] = List.empty): List[FS] =
      curfs match
        case init :+ (free @ Free(_)) =>
          rec(init, free +: acc)
        case init :+ (file @ File(_, l)) =>
          init.span:
            case Free(s) => s < l
            case _       => true
          match
            case (_, Nil) =>
              rec(init, file +: acc)
            case (before, Free(s) +: after) if s == l =>
              rec((before :+ file) ++ after, Free(l) :: acc)
            case (before, Free(s) +: after) =>
              rec((before :+ file :+ Free(s - l)) ++ after, Free(l) :: acc)
            case _ =>
              rec(init, file +: acc)
        case Nil =>
          acc
        case _ =>
          acc

    rec(fs)

  def checksum(fs: List[FS]): Long =
    fs.foldLeft(0L -> 0):
      case ((acc, idx), File(id, len)) =>
        val blockSum = id.toLong * len * (2L * idx + len - 1) / 2
        (acc + blockSum) -> (idx + len)
      case ((acc, idx), Free(len)) =>
        acc -> (idx + len)
    ._1

  override def part1(fs: Input): EResult =
    checksum(denseCompact(fs)).toRight

  override def part2(fs: Input): EResult =
    checksum(sparseCompact(fs)).toRight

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

//Year 2024 Day 09: Disk Fragmenter
//   === TEST: Sample ===
// [V] Part 1: 1928
// [V] Part 2: 2858
//
//=== Running on Real Data ===
//Year 2024 Day 09: Disk Fragmenter
//     Parse : [ 29.2ms |    3,11MB ]
// [V] Part 1: [  1.91s |   66,60MB ] -> 6448989155953
// [V] Part 2: [  3.06s |  113,80MB ] -> 6476642796832
