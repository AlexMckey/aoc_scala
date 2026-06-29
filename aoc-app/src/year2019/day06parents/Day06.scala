package year2019.day06parents

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.memo.{Cache, Memo}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2019.Year2019Day

import scala.annotation.tailrec

type Orbit = (String, String)
type Input = List[Orbit]

given Parser[Orbit] = Parser.splitAs[Orbit]("\\)")
given Parser[Input] = Parser.lines

object Day06 extends Year2019Day[Input](6, "Universal Orbit Map", "parents"):

  private def parentMap(orbits: Input): Map[String, String] =
    orbits.map(_.swap).toMap

  private def totalOrbits(orbits: Input): Int =
    val parents = parentMap(orbits)
    given Cache[String, Int] = Cache.empty
    val depth = Memo.recursive[String, Int]: (node, rec) =>
      parents.get(node).fold(0)(parent => rec(parent) + 1)

    parents.keysIterator.map(depth).sum

  private def ancestorDistances(parents: Map[String, String], node: String): Option[Map[String, Int]] =
    parents.get(node).map: firstAncestor =>
      @tailrec
      def loop(current: String, distance: Int, acc: Map[String, Int]): Map[String, Int] =
        val nextAcc = acc.updated(current, distance)
        parents.get(current) match
          case Some(parent) => loop(parent, distance + 1, nextAcc)
          case None         => nextAcc

      loop(firstAncestor, 0, Map.empty)

  private def transferPath(orbits: Input): Option[Int] =
    val parents = parentMap(orbits)
    for
      youAncestors <- ancestorDistances(parents, "YOU")
      sanAncestors <- ancestorDistances(parents, "SAN")
      distance <- youAncestors.iterator
        .flatMap: (ancestor, youDistance) =>
          sanAncestors.get(ancestor).map(_ + youDistance)
        .minOption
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

//Year 2019 Day 06 parents: Universal Orbit Map
//   === TEST: Official sample ===
// [V] Part 1: 54
// [V] Part 2: 4
//   === TEST: Direct sibling orbits ===
// [V] Part 1: 2
// [V] Part 2: 0
//
//=== Running on Real Data ===
//Year 2019 Day 06 parents: Universal Orbit Map
//     Parse : [ 24.2ms |    2,00MB ]
// [V] Part 1: [ 18.6ms |    1,21MB ] -> 227612
// [V] Part 2: [ 4.93ms |  670,55KB ] -> 454
