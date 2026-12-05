package year2026.day05

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2026.Year2026Day

import scala.annotation.tailrec

type Input = List[Key]

enum Key derives Parse:
  @fmt("[{d}]")
  case Dig(d: Int)
  @fmt("[*{d}]")
  case Mul(d: Int)
  @fmt("[/{d}]")
  case Div(d: Int)
  @fmt("[{d1}->{d2}]")
  case Rep(d1: Int, d2: Int)
  @fmt("[oct]")
  case Oct
  @fmt("[bksp]")
  case Bksp

def eval(v: Int, k: Key): Int = k match {
  case Dig(d) => if v == 0 then d else v * 10 + d
  case Mul(d) => v * d
  case Div(d) => v / d
  case Rep(d1, d2) => v.toString.replace(d1.toString.head, d2.toString.head).toInt
  case Oct => v.toOctalString.toInt
  case Bksp => if v >= 10 then v / 10 else 0
}

def evalProg(prog: Input): Int =
  prog.foldLeft(0)(eval)

def threeKeysProg(keys: Input): List[Input] =
  for
    a <- keys
    b <- keys
    c <- keys
  yield List(a, b, c)

def findAllUniqNums(keys: Input): Set[Int] =
  @tailrec
  def rec(nums: Set[Int] = Set(0), acc: Set[Int] = Set.empty): Set[Int] =
    val ns = nums.flatMap(n => keys.map(eval(n, _)))
    val uniq_ns = ns.filterNot(_ > 9999) -- acc
    if uniq_ns.isEmpty then acc else rec(uniq_ns, acc ++ uniq_ns)
  rec()

import Key.*

object Day05 extends Year2026Day[Input](5, "Perilous Pier"):

  override def part1(prog: Input): EResult =
    threeKeysProg(prog).map(evalProg).toSet.sum.toRight

  override def part2(prog: Input): EResult =
    findAllUniqNums(prog).sum.toRight

  override val tests: List[TestCase] = List(
    TestCase("Test1", "[9] [*9] [/2] [1->9] [oct] [bksp]", Some(4268) -> Some(35332647)),
  )

  override val expected: ExpectedResult = Some(21813) -> Some(41811222)

@main def run(): Unit = Day05.runStandalone

//Year 2026 Day 05: Perilous Pier
//   === TEST: Test1 ===
// [V] Part 1: 4268
// [V] Part 2: 35332647
//
//=== Running on Real Data ===
//Year 2026 Day 05: Perilous Pier
//     Parse : [ 1.14ms |  359,70KB ]
// [V] Part 1: [ 2.52ms |  359,72KB ] -> 21813
// [V] Part 2: [ 45.8ms |    1,88MB ] -> 41811222
