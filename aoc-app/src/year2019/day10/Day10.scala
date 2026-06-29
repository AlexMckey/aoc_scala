package year2019.day10

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.{CharGrid, MapGrid}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.ops.IntOps.gcd
import mckey_lib.parser.Parser
import year2019.Year2019Day

type Input = MapGrid[Char]

given Parser[Input] =
  CharGrid.parser.map(grid => MapGrid.fromGrid(grid, _ == '.'))

object Day10 extends Year2019Day[Input](10, "Monitoring Station"):

  private val VaporizedTargetIndex = 199
  private val TwoPi = math.Pi * 2

  private def asteroids(map: Input): Vector[Pos] =
    map.allPos.toVector.sortBy(pos => (pos.y, pos.x))

  private def direction(from: Pos, to: Pos): Pos =
    val delta = to - from
    val scale = delta.x.gcd(delta.y).abs
    delta / scale

  private def laserAngle(dir: Pos): Double =
    val angle = math.atan2(dir.x.toDouble, -dir.y.toDouble)
    if angle < 0 then angle + TwoPi else angle

  private def visibleFrom(station: Pos, targets: Vector[Pos]): Int =
    targets.iterator
      .filterNot(_ == station)
      .map(direction(station, _))
      .toSet
      .size

  private def bestStation(targets: Vector[Pos]): Option[(Pos, Int)] =
    targets
      .map(station => station -> visibleFrom(station, targets))
      .maxByOption(_._2)

  private def vaporizationOrder(station: Pos, targets: Vector[Pos]): Vector[Pos] =
    val byDirection =
      targets
        .filterNot(_ == station)
        .groupBy(direction(station, _))
        .view
        .mapValues(_.sortBy(station.manhattanDistance))
        .toMap

    val directions = byDirection.keys.toVector.sortBy(laserAngle)
    val maxDepth = byDirection.valuesIterator.map(_.size).maxOption.getOrElse(0)

    (0 until maxDepth).iterator
      .flatMap: depth =>
        directions.iterator.flatMap(dir => byDirection(dir).lift(depth))
      .toVector

  private def monitoringScore(map: Input): Option[Int] =
    bestStation(asteroids(map)).map(_._2)

  private def vaporizationScore(map: Input): Option[Int] =
    val targets = asteroids(map)
    for
      station <- bestStation(targets).map(_._1)
      asteroid <- vaporizationOrder(station, targets).lift(VaporizedTargetIndex)
    yield asteroid.x * 100 + asteroid.y

  override def part1(map: Input): EResult =
    monitoringScore(map)
      .toRight(AOCError.RuntimeError("No asteroids in map"))

  override def part2(map: Input): EResult =
    vaporizationScore(map)
      .toRight(AOCError.RuntimeError("Fewer than 200 asteroids can be vaporized"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Large sample",
      """.#..##.###...#######
        |##.############..##.
        |.#.######.########.#
        |.###.#######.####.#.
        |#####.##.#.##.###.##
        |..#####..#.#########
        |####################
        |#.####....###.#.#.##
        |##.#################
        |#####.##.###..####..
        |..######..##.#######
        |####.##.####...##..#
        |.#####..#.######.###
        |##...#.##########...
        |#.##########.#######
        |.####.#.###.###.#.##
        |....##.##.###..#####
        |.#.#.###########.###
        |#.#.#.#####.####.###
        |###.##.####.##.#..##""".stripMargin,
      Some(210) -> Some(802)
    )
  )

  override val expected: ExpectedResult =
    Some(267) -> Some(1309)

@main def run(): Unit = Day10.runStandalone

//Year 2019 Day 10: Monitoring Station
//   === TEST: Large sample ===
// [V] Part 1: 210
// [V] Part 2: 802
//
//=== Running on Real Data ===
//Year 2019 Day 10: Monitoring Station
//     Parse : [ 4.34ms |  661,65KB ]
// [?] Part 1: [ 21.1ms |    4,20MB ] -> 267
// [V] Part 2: [ 21.5ms |    2,56MB ] -> 1309
