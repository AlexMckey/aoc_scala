package year2026.day08

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import mckey_lib.parser.{Parse, Word}
import year2026.Year2026Day

import scala.annotation.tailrec
import scala.collection.mutable

@fmt("Seed: {seedWord}\nPassword start: {from}\nPassword length: {len}")
case class Input(seedWord: Word, from: Long, len: Int) derives Parse:
  val seed: String = seedWord.value
  val seedLen: Int = seed.length

object Day08 extends Year2026Day[Input](8, "Word Pass"):

  private def passGen(input: Input): String =
    @tailrec
    def rec(acc: String, i: Int = 1): String =
      if acc.length >= input.from + input.len then acc
      else
        val pref = acc.substring(i - 1, i + i - 1)
        rec(acc + pref.reverse, i + 1)

    rec(input.seed).slice(input.from.toInt - 1, input.from.toInt + input.len - 1)

  override def part1(data: Input): EResult =
    passGen(data).toRight
    //findPassword(data).toRight

  private def findPassword(input: Input): String =
    @tailrec
    def find(i: Long): Char =
      if i < input.seedLen then input.seed(i.toInt)
      else
        val n = i - input.seedLen
        val step = triangularRoot(n)
        val newI = step + (step - (n - triangular(step)))
        find(newI)

    Seq.tabulate(input.len)(i => find(input.from + i - 1)).mkString

  override def part2(data: Input): EResult =
    findPassword(data.copy(from = data.from + 100000000000000L)).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "Seed: abcde\nPassword start: 60\nPassword length: 8",
      Some("dceacbed") -> Some("edebcaac"),
    ),
  )

  override val expected: ExpectedResult = Some("vvbgdvckbqrdkvcq") -> Some("cqrkdgbvdgbvcqqb")

@main def run(): Unit = Day08.runStandalone

//Year 2026 Day 08: Word Pass
//   === TEST: Test1 ===
// [V] Part 1: dceacbed
// [V] Part 2: edebcaac
//
//=== Running on Real Data ===
//Year 2026 Day 08: Word Pass
//     Parse : [ 0.17ms |  368,02KB ]
// [V] Part 1: [ 0.61ms |  220,81KB ] -> vvbgdvckbqrdkvcq
// [V] Part 2: [ 0.68ms |   73,62KB ] -> cqrkdgbvdgbvcqqb
