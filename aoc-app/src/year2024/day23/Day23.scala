package year2024.day23

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2024.Year2024Day

type Edge = (String, String)

case class LAN(edges: List[Edge]):
  lazy val adjacency: Map[String, Set[String]] =
    edges
      .flatMap((from, to) => List(from -> to, to -> from))
      .groupMap(_._1)(_._2)
      .view
      .mapValues(_.toSet)
      .toMap

  def triangleCount: Int =
    adjacency.iterator
      .flatMap { case (first, firstNeighbors) =>
        firstNeighbors.iterator
          .filter(first < _)
          .flatMap { second =>
            (firstNeighbors intersect adjacency(second)).iterator
              .filter(second < _)
              .map(third => Set(first, second, third))
          }
      }
      .count(_.exists(_.startsWith("t")))

  def maximumClique: Set[String] =
    var best = Set.empty[String]

    def search(current: Set[String], possible: Set[String], excluded: Set[String]): Unit =
      if possible.isEmpty && excluded.isEmpty then
        if current.size > best.size then best = current
      else
        val pivot = (possible ++ excluded).maxBy(node => (adjacency(node) intersect possible).size)
        var remaining = possible
        var nextExcluded = excluded
        for node <- possible -- adjacency(pivot) do
          search(current + node, remaining intersect adjacency(node), nextExcluded intersect adjacency(node))
          remaining -= node
          nextExcluded += node

    search(Set.empty, adjacency.keySet, Set.empty)
    best

given Parser[Edge] = Parser.splitAs[Edge]("-")
given Parser[LAN] = Parser.nonEmptyLines[Edge].map(LAN.apply)

object Day23 extends Year2024Day[LAN](23, "LAN Party"):
  private val sample =
    """kh-tc
      |qp-kh
      |de-cg
      |ka-co
      |yn-aq
      |qp-ub
      |cg-tb
      |vc-aq
      |tb-ka
      |wh-tc
      |yn-cg
      |kh-ub
      |ta-co
      |de-co
      |tc-td
      |tb-wq
      |wh-td
      |ta-ka
      |td-qp
      |aq-cg
      |wq-ub
      |ub-vc
      |de-ta
      |wq-aq
      |wq-vc
      |wh-yn
      |ka-de
      |kh-ta
      |co-tc
      |wh-qp
      |tb-vc
      |td-yn""".stripMargin

  override def part1(lan: LAN): EResult =
    lan.triangleCount.toRight

  override def part2(lan: LAN): EResult =
    lan.maximumClique.toList.sorted.mkString(",").toRight

  override val tests: List[TestCase] = List(
    TestCase("Official sample", sample, Some(7) -> Some("co,de,ka,ta"))
  )

  override val expected: ExpectedResult =
    Some(1370) -> Some("am,au,be,cm,fo,ha,hh,im,nt,os,qz,rr,so")

@main def run(): Unit = Day23.runStandalone

//Year 2024 Day 23: LAN Party
//   === TEST: Official sample ===
// [V] Part 1: 7
// [V] Part 2: co,de,ka,ta
//
//=== Running on Real Data ===
//Year 2024 Day 23: LAN Party
//     Parse : [ 32.0ms | 4.37MB ]
// [V] Part 1: [ 65.6ms | 1.85MB ] -> 1370
// [V] Part 2: [ 107.ms | 2.10MB ] -> am,au,be,cm,fo,ha,hh,im,nt,os,qz,rr,so
