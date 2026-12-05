package year2026.day05fast

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2026.Year2026Day

import scala.collection.mutable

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

  def apply(v: Int): Int = this match
    case Dig(d)      => if v == 0 then d else v * 10 + d
    case Mul(d)      => v * d
    case Div(d)      => v / d
    case Rep(d1, d2) => v.toString.replace(d1.toString.head, d2.toString.head).toInt
    case Oct         => v.toOctalString.toInt
    case Bksp        => if v >= 10 then v / 10 else 0

object Day05 extends Year2026Day[Input](5, "Perilous Pier", "fast"):

  override def part1(keys: Input): EResult =
    val nums = mutable.Set.empty[Int]
    for
      a <- keys
      b <- keys
      c <- keys
    do nums += c(b(a(0)))
    nums.sum.toRight

  override def part2(keys: Input): EResult =
    val seen = mutable.Set.empty[Int]
    val queue = mutable.Queue(0)
    while queue.nonEmpty do
      val v = queue.dequeue()
      keys.foreach: k =>
        val n = k(v)
        if n <= 9999 && seen.add(n) then queue.enqueue(n)
    seen.sum.toRight

  override val tests: List[TestCase] = List(
    TestCase("Test1", "[9] [*9] [/2] [1->9] [oct] [bksp]", Some(4268) -> Some(35332647)),
  )

  override val expected: ExpectedResult = Some(21813) -> Some(41811222)

@main def run(): Unit = Day05.runStandalone

//Year 2026 Day 05 fast: Perilous Pier
//   === TEST: Test1 ===
// [V] Part 1: 4268
// [V] Part 2: 35332647
//
//=== Running on Real Data ===
//Year 2026 Day 05 fast: Perilous Pier
//     Parse : [ 1.25ms |  627,87KB ]
// [V] Part 1: [ 6.48ms |  117,74KB ] -> 21813
// [V] Part 2: [ 36.7ms |    4,34MB ] -> 41811222

