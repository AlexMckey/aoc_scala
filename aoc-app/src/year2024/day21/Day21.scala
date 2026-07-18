package year2024.day21

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.{Dir, Dirs, Pos}
import mckey_lib.graph.{LabeledEdge, LabeledGraph}
import mckey_lib.grid.{CharGrid, Grid}
import mckey_lib.memo.{Cache, Memo}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2024.Year2024Day

type Input = List[String]

given Parser[Input] = Parser.nonEmptyLines[String]

object Day21 extends Year2024Day[Input](21, "Keypad Conundrum"):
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

  private def graph(pad: CharGrid): LabeledGraph[Char, Char] =
    LabeledGraph.fromEdges:
      pad.iterator.collect:
        case (from, key) if key != ' ' =>
          Dirs.Axis.iterator.collect:
            case direction if pad.get(from + direction).exists(_ != ' ') =>
              val to = from + direction
              LabeledEdge(key, pad(to), arrow(from, to))
      .flatten.toList

  private val numberGraph = graph(numberPad)
  private val directionGraph = graph(directionPad)

  private def presses(edges: List[LabeledEdge[Char, Char]]): List[Char] =
    edges.map(_.label) :+ 'A'

  private def codeLength(depth: Int, code: List[Char]): Long =
    given Cache[(Int, List[Char]), Long] = Cache.empty

    def count(stage: Int, keys: List[Char]): Long =
      if stage == depth then keys.size
      else
        val pad = if stage == 0 then numberGraph else directionGraph
        ('A' :: keys).sliding(2).map:
          case from :: to :: Nil =>
            pad.shortestPaths(from, to)
              .map(presses)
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

//Year 2024 Day 21: Keypad Conundrum
//   === TEST: Official sample ===
// [V] Part 1: 126384
// [V] Part 2: 154115708116294
//
//=== Running on Real Data ===
//Year 2024 Day 21: Keypad Conundrum
//     Parse : [ 0.09ms | 627.70KB ]
// [V] Part 1: [ 9.69ms | 1.56MB ] -> 217662
// [V] Part 2: [ 30.3ms | 6.17MB ] -> 263617786809000
