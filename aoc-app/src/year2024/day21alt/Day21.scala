package year2024.day21alt

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.memo.{Cache, Memo}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.traverse.DFS
import year2024.Year2024Day

type Input = List[String]

given Parser[Input] = Parser.nonEmptyLines[String]

object Day21 extends Year2024Day[Input](21, "Keypad Conundrum", "dfs-paths"):
  private val sample =
    """029A
      |980A
      |179A
      |456A
      |379A""".stripMargin

  private val numberPad = CharGrid.fromString("789\n456\n123\n 0A")
  private val directionPad = CharGrid.fromString(" ^A\n<v>")

  private def arrow(from: Pos, to: Pos): Char = Dir.between(from, to) match
    case Dir.N => '^'
    case Dir.E => '>'
    case Dir.S => 'v'
    case Dir.W => '<'

  private def shortestPresses(pad: CharGrid, from: Char, to: Char): Iterator[List[Char]] =
    val start = pad.posOf(from).get
    val end = pad.posOf(to).get
    val neighbors = pad.near(Dirs.Axis)((grid, _, next) => grid(next) != ' ')
    val paths = DFS(start, neighbors).findAllPaths(end)
    val shortest = paths.map(_.size).min
    paths.iterator.filter(_.size == shortest).map:
      _.sliding(2).collect { case from :: to :: Nil => arrow(from, to) }.toList :+ 'A'

  private def codeLength(depth: Int, code: List[Char]): Long =
    given Cache[(Int, List[Char]), Long] = Cache.empty

    def count(stage: Int, keys: List[Char]): Long =
      if stage == depth then keys.size
      else
        val pad = if stage == 0 then numberPad else directionPad
        ('A' :: keys).sliding(2).map:
          case from :: to :: Nil =>
            shortestPresses(pad, from, to)
              .map(next => Memo(stage -> next)(count(stage + 1, next)))
              .min
          case _ => 0L
        .sum

    count(0, code)

  private def complexity(code: String, robots: Int): Long =
    codeLength(robots + 1, code.toList) * code.init.toLong

  private def solve(codes: Input, robots: Int): Long = codes.iterator.map(complexity(_, robots)).sum

  override def part1(codes: Input): EResult = solve(codes, 2).toRight
  override def part2(codes: Input): EResult = solve(codes, 25).toRight
  override val tests: List[TestCase] = List(TestCase("Official sample", sample, Some(126384L) -> Some(154115708116294L)))
  override val expected: ExpectedResult = Some(217662L) -> Some(263617786809000L)

@main def run(): Unit = Day21.runStandalone

//Year 2024 Day 21 dfs-paths: Keypad Conundrum
//   === TEST: Official sample ===
// [V] Part 1: 126384
// [V] Part 2: 154115708116294
//
//=== Running on Real Data ===
//Year 2024 Day 21 dfs-paths: Keypad Conundrum
//     Parse : [ 0.20ms | 628.35KB ]
// [V] Part 1: [ 9.85ms | 2.35MB ] -> 217662
// [V] Part 2: [ 49.9ms | 3.12MB ] -> 263617786809000
