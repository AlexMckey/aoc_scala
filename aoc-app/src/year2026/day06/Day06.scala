package year2026.day06

import mckey_lib.geometry.grid.Pos
import mckey_lib.traverse.BFS
import mckey_lib.aoc.*
import mckey_lib.syntax.*
import year2026.Year2026Day

type LightId = Int

private val realAnchors = Map(1 -> Pos(47, 30), 2 -> Pos(29, 59), 3 -> Pos(56, 35))
private val realTarget = 2026

@fmt("{id} {x},{y}")
case class Anchor(id: LightId, x: Int, y: Int) derives Parse:
  def pos: Pos = Pos(x, y)

@fmt("{target}\n{anchors:line}")
case class Placement(target: LightId, anchors: List[Anchor]) derives Parse:
  def anchorMap: Map[LightId, Pos] = anchors.map(anchor => anchor.id -> anchor.pos).toMap

case class Input(wiring: LightsWiring, anchors: Map[LightId, Pos], target: LightId)

@fmt("{from}-{other:comma}")
case class Wires(from: LightId, other: Set[LightId]) derives Parse

@fmt("{wires:line}")
case class LightsWiring(wires: List[Wires]) derives Parse:
  private val wiring =
    wires.foldLeft(Map.empty[LightId, Set[LightId]].withDefaultValue(Set.empty)):
      (graph, wire) =>
        wire.other.foldLeft(graph): (acc, to) =>
          acc
            .updated(wire.from, acc(wire.from) + to)
            .updated(to, acc(to) + wire.from)
  private val cornerIds = wiring.filter(_._2.size == 2).keys.toList
  private val corner1 = cornerIds.min
  private val fromCorner1 = BFS(corner1, wiring).traverse
  private val corner2 = cornerIds.filter(_ != corner1).minBy(fromCorner1)
  private val fromCorner2 = BFS(corner2, wiring).traverse
  private val side = fromCorner2.maxBy(_._2)._2 / 2
  val centerLight: LightId =
    fromCorner1.collectFirst:
      case (id, dist) if dist == side && fromCorner2(id) == side => id
    .get
  private val grid = fromCorner1.map: (id, dist) =>
    val x = (dist - fromCorner2(id) + side) / 2
    id -> Pos(x, dist - x)
  def place(anchors: Map[LightId, Pos]): Option[LightId => Pos] =
    val checks = anchors.filter(_._1 != 1)
    Pos.allTransformations
      .map(transform => (id: LightId) => anchors(1) + transform(grid(id) - grid(1)))
      .find(placed => checks.forall((id, pos) => placed(id) == pos))

object Day06 extends Year2026Day[Input](6, "Obscured Airfield"):

  override def parse(input: String): Parsed[Input] =
    val parts = input.replace("\r\n", "\n").split("\n\n", 2)
    for
      wiring <- summon[Parse[LightsWiring]].parse(parts(0))
      (target, anchors) <-
        if parts.length == 1 then Right(realTarget -> realAnchors)
        else summon[Parse[Placement]].parse(parts(1)).map(placement => placement.target -> placement.anchorMap)
    yield Input(wiring, anchors, target)

  override def part1(data: Input): EResult =
    data.wiring.centerLight.toRight

  override def part2(data: Input): EResult =
    data.wiring.place(data.anchors)
      .map: placed =>
        val res = placed(data.target)
        s"${res.x},${res.y}"
      .toRight(AOCError.RuntimeError("no placement matches the anchors"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1",
      """7-8
        |6-9,8
        |1-4,6
        |5-7,6,2
        |9-2,4
        |3-1
        |8-3
        |
        |7
        |1 11,20
        |2 10,22
        |3 12,20""".stripMargin,
      Some(6) -> Some("12,22"),
    ),
  )

  override val expected: ExpectedResult = Some(1079) -> Some("31,40")

@main def run(): Unit = Day06.runStandalone

//Year 2026 Day 06: Obscured Airfield
//   === TEST: Test1 ===
// [V] Part 1: 6
// [V] Part 2: 12,22
//
//=== Running on Real Data ===
//Year 2026 Day 06: Obscured Airfield
//     Parse : [ 56.0ms |    2,40MB ]
// [V] Part 1: [ 0.96ms |   97,98KB ] -> 1079
// [V] Part 2: [ 1.02ms |   97,98KB ] -> 31,40
