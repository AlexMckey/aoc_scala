package year2026.day05bfs

import mckey_lib.aoc.*
import mckey_lib.algo.*
import mckey_lib.syntax.*
import year2026.Year2026Day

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

import Key.*

def eval(v: Int, k: Key): Int = k match
  case Dig(d)      => if v == 0 then d else v * 10 + d
  case Mul(d)      => v * d
  case Div(d)      => v / d
  case Rep(d1, d2) => v.toString.replace(d1.toString.head, d2.toString.head).toInt
  case Oct         => v.toOctalString.toInt
  case Bksp        => if v >= 10 then v / 10 else 0

def evalProg(prog: Input): Int =
  prog.foldLeft(0)(eval)

object Day05 extends Year2026Day[Input](5, "Perilous Pier", "bfs"):

  override def part1(prog: Input): EResult =
    val programs =
      for
        a <- prog
        b <- prog
        c <- prog
      yield List(a, b, c)
    programs.map(evalProg).toSet.sum.toRight

  override def part2(prog: Input): EResult =
    BFS.floodFill(0, v => prog.map(k => eval(v, k)).filter(_ <= 9999)).sum.toRight

  override val tests: List[TestCase] = List(
    TestCase("Test1", "[9] [*9] [/2] [1->9] [oct] [bksp]", Some(4268) -> Some(35332647)),
  )

  override val expected: ExpectedResult = Some(21813) -> Some(41811222)

@main def run(): Unit = Day05.runStandalone

//Year 2026 Day 05 bfs: Perilous Pier
//   === TEST: Test1 ===
// [V] Part 1: 4268
// [V] Part 2: 35332647
//
//=== Running on Real Data ===
//Year 2026 Day 05 bfs: Perilous Pier
//     Parse : [ 4.10ms |  713,76KB ]
// [V] Part 1: [ 6.23ms |  317,25KB ] -> 21813
// [V] Part 2: [ 60.1ms |    2,52MB ] -> 41811222

