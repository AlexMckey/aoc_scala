package year2025.day07

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.collection.sumToMap
import mckey_lib.geometry.grid.*
import mckey_lib.grid.CharGrid
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2025.Year2025Day

import scala.annotation.tailrec

type Input = CharGrid

given Parser[Input] = CharGrid.parser

case class Beam(pos: Pos, dir: Dir)

object Day07 extends Year2025Day[Input](7, "Laboratories"):

  private val cellOffsets: Map[Char, Seq[Dir]] = Map(
    'S' -> Seq(Dir.S),
    '.' -> Seq(Dir.S),
    '^' -> Seq(Dir.E, Dir.W),
  )

  def splitCount(grid: CharGrid): Int =
    val splitters = grid.allPosOf('^').toSet
    val start = grid.posOf('S').get

    def step(beam: Beam): Beam =
      beam.copy(pos = beam.pos.toDir(beam.dir, 2))

    @tailrec
    def rec(beams: Set[Beam], count: Int = 0): Int =
      if !beams.forall(beam => grid.contains(beam.pos)) then count
      else
        val stepBeams = beams.map(step)
        val split = stepBeams.map(_.pos).intersect(splitters)
        val splitBeams = split.flatMap: pos =>
          Set(Beam(pos + Dir.E, Dir.S), Beam(pos + Dir.W, Dir.S))
        rec(stepBeams.filterNot(beam => split.contains(beam.pos)) ++ splitBeams, count + split.size)

    rec(Set(Beam(start, Dir.S)))

  def countTimelines(grid: CharGrid): Long =
    @tailrec
    def helper(y: Int, xs: Map[Int, Long]): Long =
      if y >= grid.height then xs.values.sum
      else
        val next =
          (for
            (x, count) <- xs.iterator
            pos = Pos(x, y)
            offset <- cellOffsets(grid(pos))
          yield (pos + offset).x -> count)
            .sumToMap(identity)

        helper(y + 1, next)

    helper(0, Map(grid.posOf('S').get.x -> 1L))

  override def part1(grid: Input): EResult =
    splitCount(grid).toRight

  override def part2(grid: Input): EResult =
    countTimelines(grid).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """.......S.......
        |...............
        |.......^.......
        |...............
        |......^.^......
        |...............
        |.....^.^.^.....
        |...............
        |....^.^...^....
        |...............
        |...^.^...^.^...
        |...............
        |..^...^.....^..
        |...............
        |.^.^.^.^.^...^.
        |...............""".stripMargin,
      Some(21) -> Some(40)
    )
  )

  override val expected: ExpectedResult =
    Some(1541) -> Some(80158285728929L)

@main def run(): Unit = Day07.runStandalone

//Year 2025 Day 07: Laboratories
//   === TEST: Official sample ===
// [V] Part 1: 21
// [V] Part 2: 40
//
//=== Running on Real Data ===
//Year 2025 Day 07: Laboratories
//     Parse : [ 6.66ms | 590,81KB ]
// [V] Part 1: [ 33.4ms | 4,00MB ] -> 1541
// [V] Part 2: [ 31.3ms | 310,95KB ] -> 80158285728929
