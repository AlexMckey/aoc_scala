package year2019.day06

import mckey_lib.aoc.*
import mckey_lib.algo.*
import mckey_lib.syntax.*
import year2019.Year2019Day

@fmt("{parent}){child}")
case class Orbit(parent: Word, child: Word) derives Parse

type Input = List[Orbit]

object Day06 extends Year2019Day[Input](6, "Universal Orbit Map"):

  private def totalOrbits(orbits: Input): Int =
    val children = orbits.groupMap(_.parent.value)(_.child.value)
    val next: Neighbors[String] = children.getOrElse(_, Nil)
    BFS("COM", next).traverse.values.sum

  private def transferPath(orbits: Input): Option[Int] =
    val graph =
      orbits.foldLeft(Map.empty[String, List[String]].withDefaultValue(Nil)):
        case (acc, Orbit(parent, child)) =>
          val p = parent.value
          val c = child.value
          acc
            .updated(p, c :: acc(p))
            .updated(c, p :: acc(c))

    val parents = orbits.map(o => o.child.value -> o.parent.value).toMap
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
