package year2025.day08

import mckey_lib.aoc_sol.{EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos3D
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import year2025.Year2025Day

import scala.collection.mutable

type Input = List[Pos3D]

given Parser[Input] = Parser.nonEmptyLines[Pos3D]

object Day08 extends Year2025Day[Input](8, "Playground"):

  private case class Edge(a: Pos3D, b: Pos3D, distance2: Long)

  private final class DisjointSet[A](values: Iterable[A]):
    private val parent = mutable.Map(values.map(value => value -> value).toSeq*)
    private val sizes = mutable.Map(values.map(value => value -> 1).toSeq*)
    private var maxSize = if parent.isEmpty then 0 else 1

    def find(value: A): A =
      val p = parent(value)
      if p == value then value
      else
        val root = find(p)
        parent(value) = root
        root

    def union(a: A, b: A): Boolean =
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
      parent.keysIterator.map(find).toSet.iterator.map(sizes).toVector

    def largestSize: Int = maxSize

  private def sortedEdges(points: List[Pos3D]): Vector[Edge] =
    points
      .combinations(2)
      .map:
        case List(a, b) => Edge(a, b, a <-> b)
        case other      => throw new IllegalStateException(s"Expected a pair, got ${other.size} points")
      .toVector
      .sortBy(_.distance2)

  private def largestCircuitProduct(points: List[Pos3D], edgeCount: Int): Long =
    val ds = DisjointSet(points)
    sortedEdges(points).take(edgeCount).foreach(edge => ds.union(edge.a, edge.b))
    ds.componentSizes.sorted(using Ordering.Int.reverse).take(3).map(_.toLong).product

  private def fullCircuitLastXProduct(points: List[Pos3D]): Long =
    val ds = DisjointSet(points)
    var lastJoined: Option[Edge] = None
    val targetSize = points.size

    sortedEdges(points).iterator
      .takeWhile(_ => ds.largestSize < targetSize)
      .foreach: edge =>
        if ds.union(edge.a, edge.b) then lastJoined = Some(edge)

    lastJoined.fold(0L)(edge => edge.a.x.toLong * edge.b.x.toLong)

  override def part1(points: Input): EResult =
    largestCircuitProduct(points, points.length).toRight

  override def part2(points: Input): EResult =
    fullCircuitLastXProduct(points).toRight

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

//Year 2025 Day 08: Playground
//   === TEST: Official sample ===
// [V] Part 1: 45
// [V] Part 2: 25272
//
//=== Running on Real Data ===
//Year 2025 Day 08: Playground
//     Parse : [ 14.8ms | 1,33MB ]
// [V] Part 1: [ 2.05s | 102,88MB ] -> 72150
// [V] Part 2: [ 1.83s | 159,05MB ] -> 3926518899
