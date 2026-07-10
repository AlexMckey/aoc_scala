package year2024.day17formula

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import year2024.Year2024Day
import year2024.day17.{Day17 as GenericDay17, Input}
import year2024.day17.given

object Day17 extends Year2024Day[Input](17, "Chronospatial Computer", "formula"):
  private def outputDigit(a: Long): Int =
    (((a & 7) ^ (a >> ((a & 7) ^ 3).toInt)) & 7).toInt

  private def findQuine(program: Vector[Int]): Option[Long] =
    def search(index: Int, prefix: Long): Option[Long] =
      (0L until 8).iterator
        .map: digit =>
          val candidate = prefix * 8 + digit
          if candidate != 0 && outputDigit(candidate) == program(index) then
            if index == 0 then Some(candidate) else search(index - 1, candidate)
          else None
        .collectFirst { case Some(candidate) => candidate }

    search(program.length - 1, 0L)

  override def part1(computer: Input): EResult = GenericDay17.part1(computer)

  override def part2(computer: Input): EResult =
    findQuine(computer.program).toRight(AOCError.Unsolved("No quine register A found"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Official output sample",
      """Register A: 729
        |Register B: 0
        |Register C: 0
        |
        |Program: 0,1,5,4,3,0""".stripMargin,
      Some("4,6,3,5,6,3,5,2,1,0") -> None
    )
  )

  override val expected: ExpectedResult =
    Some("1,5,3,0,2,5,2,5,3") -> Some(108107566389757L)

@main def run(): Unit = Day17.runStandalone

//Year 2024 Day 17 formula: Chronospatial Computer
//   === TEST: Official output sample ===
// [V] Part 1: 4,6,3,5,6,3,5,2,1,0
//
//=== Running on Real Data ===
//Year 2024 Day 17 formula: Chronospatial Computer
//     Parse : [ 0.68ms | 377.35KB ]
// [V] Part 1: [ 2.90ms | 226.41KB ] -> 1,5,3,0,2,5,2,5,3
// [V] Part 2: [ 3.27ms | 75.48KB ] -> 108107566389757
