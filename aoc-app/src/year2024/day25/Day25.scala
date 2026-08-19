package year2024.day25

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2024.Year2024Day

case class KeyLock(isLock: Boolean, pins: List[Int]):
  def fits(other: KeyLock): Boolean =
    isLock != other.isLock && pins.zip(other.pins).forall((a, b) => a + b <= 5)

type Input = List[KeyLock]

object Day25 extends Year2024Day[Input](25, "Code Chronicle"):

  override def parse(input: String): Parsed[Input] =
    input.split("\n\n").iterator.map: block =>
      val lines = block.linesIterator.toList
      KeyLock(lines.head.head == '#', lines.transpose.map(_.count(_ == '#') - 1))
    .toList
    .toRight

  private val sample = """#####
    |.####
    |.####
    |.####
    |.#.#.
    |.#...
    |.....
    |
    |#####
    |##.##
    |.#.##
    |...##
    |...#.
    |...#.
    |.....
    |
    |.....
    |#....
    |#....
    |#...#
    |#.#.#
    |#.###
    |#####
    |
    |.....
    |.....
    |#.#..
    |###..
    |###.#
    |###.#
    |#####
    |
    |.....
    |.....
    |.....
    |#....
    |#.#..
    |#.#.#
    |#####""".stripMargin

  override def part1(keyLocks: Input): EResult =
    val (locks, keys) = keyLocks.partition(_.isLock)
    (for lock <- locks; key <- keys yield lock.fits(key)).count(identity).toRight

  override def part2(keyLocks: Input): EResult =
    "Congratulation!!!".toRight

  override val tests: List[TestCase] = List(
    TestCase("Official sample", sample, Some(3) -> Some("Congratulation!!!"))
  )

  override val expected: ExpectedResult =
    Some(3307) -> Some("Congratulation!!!")

@main def run(): Unit = Day25.runStandalone

// Year 2024 Day 25: Code Chronicle
//   === TEST: Official sample ===
// [V] Part 1: 3
// [V] Part 2: Congratulation!!!
//
// === Running on Real Data ===
// Year 2024 Day 25: Code Chronicle
//     Parse : [ 31.7ms | 2.37MB ]
// [V] Part 1: [ 37.2ms | 5.29MB ] -> 3307
// [V] Part 2: [ 0.60ms | 1.80MB ] -> Congratulation!!!
