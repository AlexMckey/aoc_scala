package year2024.day22

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2024.Year2024Day

type Input = List[Long]
type Changes = (Int, Int, Int, Int)

given Parser[Input] = Parser.nonEmptyLines[Long]

object Day22 extends Year2024Day[Input](22, "Monkey Market"):
  private val modulus = 16777216L

  private val part1Sample =
    """1
      |10
      |100
      |2024""".stripMargin

  private val part2Sample =
    """1
      |2
      |3
      |2024""".stripMargin

  private def next(secret: Long): Long =
    val afterFirst = (secret ^ (secret << 6)) % modulus
    val afterSecond = (afterFirst ^ (afterFirst >> 5)) % modulus
    (afterSecond ^ (afterSecond << 11)) % modulus

  private def prices(seed: Long): Iterator[Int] =
    Iterator.iterate(seed)(next).take(2001).map(_.toInt % 10)

  private def firstSales(seed: Long): Iterator[(Changes, Int)] =
    prices(seed).sliding(5).collect:
      case Seq(a, b, c, d, e) => (b - a, c - b, d - c, e - d) -> e
    .distinctBy(_._1)

  override def part1(seeds: Input): EResult =
    seeds.iterator.map(Iterator.iterate(_)(next).drop(2000).next()).sum.toRight

  override def part2(seeds: Input): EResult =
    seeds.flatMap(firstSales).groupMapReduce(_._1)(_._2)(_ + _).values.max.toRight

  override val tests: List[TestCase] = List(
    TestCase("Official part 1 sample", part1Sample, Some(37327623L) -> None),
    TestCase("Official part 2 sample", part2Sample, None -> Some(23))
  )

  override val expected: ExpectedResult = Some(16039090236L) -> Some(1808)

@main def run(): Unit = Day22.runStandalone

//Year 2024 Day 22: Monkey Market
//   === TEST: Official part 1 sample ===
// [V] Part 1: 37327623
// [?] Part 2: 24
//   === TEST: Official part 2 sample ===
// [?] Part 1: 37990510
// [V] Part 2: 23
//
//=== Running on Real Data ===
//Year 2024 Day 22: Monkey Market
//     Parse : [ 6.44ms | 706.40KB ]
// [V] Part 1: [ 35.9ms | 62.84MB ] -> 16039090236
// [V] Part 2: [ 2.33s | 379.96MB ] -> 1808
