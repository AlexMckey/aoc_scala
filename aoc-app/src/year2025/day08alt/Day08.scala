package year2025.day08alt

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos3D
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2025.Year2025Day

case class Edge(a: Int, b: Int, ax: Int, bx: Int, distance2: Long)

case class Problem(points: Vector[Pos3D], edges: Vector[Edge])

type Input = Problem

private def sortedEdges(points: Vector[Pos3D]): Vector[Edge] =
  (for
    a <- points.indices.iterator
    b <- (a + 1 until points.length).iterator
    pa = points(a)
    pb = points(b)
  yield Edge(a, b, pa.x, pb.x, pa <-> pb))
    .toVector
    .sortBy(_.distance2)

given Parser[Input] =
  Parser.nonEmptyLines[Pos3D].map: points =>
    val indexedPoints = points.toVector
    Problem(indexedPoints, sortedEdges(indexedPoints))

object Day08 extends Year2025Day[Input](8, "Playground", "cached-edges"):

  private final class DisjointSet(size: Int):
    private val parent = Array.tabulate(size)(identity)
    private val sizes = Array.fill(size)(1)
    private var maxSize = if size == 0 then 0 else 1

    def find(value: Int): Int =
      val p = parent(value)
      if p == value then value
      else
        val root = find(p)
        parent(value) = root
        root

    def union(a: Int, b: Int): Boolean =
      val rootA = find(a)
      val rootB = find(b)
      if rootA == rootB then false
      else
        val sizeA = sizes(rootA)
        val sizeB = sizes(rootB)
        if sizeA < sizeB then
          parent(rootA) = rootB
          sizes(rootB) = sizeA + sizeB
          maxSize = maxSize max sizes(rootB)
        else
          parent(rootB) = rootA
          sizes(rootA) = sizeA + sizeB
          maxSize = maxSize max sizes(rootA)
        true

    def componentSizes: Vector[Int] =
      parent.indices.iterator.map(find).toSet.iterator.map(sizes).toVector

    def largestSize: Int = maxSize

  private def largestCircuitProduct(data: Input): Long =
    val ds = DisjointSet(data.points.length)
    data.edges.take(data.points.length).foreach(edge => ds.union(edge.a, edge.b))
    ds.componentSizes.sorted(using Ordering.Int.reverse).take(3).map(_.toLong).product

  private def fullCircuitLastXProduct(data: Input): Long =
    val ds = DisjointSet(data.points.length)
    var lastJoined: Option[Edge] = None
    val targetSize = data.points.length

    data.edges.iterator
      .takeWhile(_ => ds.largestSize < targetSize)
      .foreach: edge =>
        if ds.union(edge.a, edge.b) then lastJoined = Some(edge)

    lastJoined.fold(0L)(edge => edge.ax.toLong * edge.bx.toLong)

  override def part1(data: Input): EResult =
    largestCircuitProduct(data).toRight

  override def part2(data: Input): EResult =
    fullCircuitLastXProduct(data).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """162,817,812
        |57,618,57
        |906,360,560
        |592,479,940
        |352,342,300
        |466,668,158
        |542,29,236
        |431,825,988
        |739,650,466
        |52,470,668
        |216,146,977
        |819,987,18
        |117,168,530
        |805,96,715
        |346,949,466
        |970,615,88
        |941,993,340
        |862,61,35
        |984,92,344
        |425,690,689""".stripMargin,
      Some(45) -> Some(25272)
    )
  )

  override val expected: ExpectedResult =
    Some(72150) -> Some(3926518899L)

@main def run(): Unit = Day08.runStandalone

//Year 2025 Day 08 cached-edges: Playground
//   === TEST: Official sample ===
// [V] Part 1: 45
// [V] Part 2: 25272
//
//=== Running on Real Data ===
//Year 2025 Day 08 cached-edges: Playground
//     Parse : [ 512.ms | 90,00MB ]
// [V] Part 1: [ 8.59ms | 1024,00KB ] -> 72150
// [V] Part 2: [ 4.12ms | 1024,00KB ] -> 3926518899
