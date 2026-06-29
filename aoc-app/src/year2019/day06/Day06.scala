package year2019.day06

import mckey_lib.Neighbors
import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.traverse.BFS
import year2019.Year2019Day

type Orbit = (String, String)
type Input = List[Orbit]

given Parser[Orbit] = Parser.splitAs[Orbit]("\\)")
given Parser[Input] = Parser.lines

object Day06 extends Year2019Day[Input](6, "Universal Orbit Map"):

  private def totalOrbits(orbits: Input): Int =
    val children = orbits.groupMap(_._1)(_._2)
    val next: Neighbors[String] = children.getOrElse(_, Nil)
    BFS("COM", next).traverse.values.sum

  private def transferPath(orbits: Input): Option[Int] =
    val graph =
      orbits.foldLeft(Map.empty[String, List[String]].withDefaultValue(Nil)):
        case (acc, (parent, child)) =>
          acc
            .updated(parent, child :: acc(parent))
            .updated(child, parent :: acc(child))

    val parents = orbits.map(_.swap).toMap
    val next: Neighbors[String] = graph.getOrElse(_, Nil)
    for
      start <- parents.get("YOU")
      goal <- parents.get("SAN")
      distance <- BFS(start, next).distanceTo(goal)
    yield distance

  override def part1(orbits: Input): EResult =
    totalOrbits(orbits).toRight

  override def part2(orbits: Input): EResult =
    transferPath(orbits)
      .toRight(AOCError.RuntimeError("No orbital transfer path from YOU to SAN"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """COM)B
        |B)C
        |C)D
        |D)E
        |E)F
        |B)G
        |G)H
        |D)I
        |E)J
        |J)K
        |K)L
        |K)YOU
        |I)SAN""".stripMargin,
      Some(54) -> Some(4)
    ),
    TestCase(
      "Direct sibling orbits",
      """COM)YOU
        |COM)SAN""".stripMargin,
      Some(2) -> Some(0)
    )
  )

  override val expected: ExpectedResult =
    Some(227612) -> Some(454)

@main def run(): Unit = Day06.runStandalone

//Year 2019 Day 06: Universal Orbit Map
//   === TEST: Official sample ===
// [V] Part 1: 54
// [V] Part 2: 4
//   === TEST: Direct sibling orbits ===
// [V] Part 1: 2
// [V] Part 2: 0
//
//=== Running on Real Data ===
//Year 2019 Day 06: Universal Orbit Map
//     Parse : [ 25.5ms |    2,00MB ]
// [V] Part 1: [ 22.1ms |    1,67MB ] -> 227612
// [V] Part 2: [ 13.8ms |    2,22MB ] -> 454
