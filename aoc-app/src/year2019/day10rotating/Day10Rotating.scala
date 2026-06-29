package year2019.day10rotating

import mckey_lib.aoc_sol.{AOCError, EResult, TestCase, ExpectedResult}
import mckey_lib.parser.Parser
import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.{MapGrid, CharGrid}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.ops.IntOps.gcd
import year2019.Year2019Day

type Input = MapGrid[Char]

given Parser[Input] =
  CharGrid.parser.map(grid => MapGrid.fromGrid(grid, _ == '.'))

object Day10Rotating extends Year2019Day[Input](10, "Monitoring Station", "rotating"):

  private val VaporizedTargetIndex = 199

  private def asteroids(map: Input): Set[Pos] =
    map.allPos.toSet

  private def laserAngle(station: Pos, asteroid: Pos): Double =
    -math.atan2(
      (asteroid.x - station.x).toDouble,
      (asteroid.y - station.y).toDouble
    )

  extension (self: Set[Pos])
    private def visibleFrom(station: Pos): Iterable[Pos] =
      (self - station)
        .foldLeft(Map.empty[Pos, Pos]):
          (closest, asteroid) =>
            val delta = station - asteroid
            val scale = delta.x.gcd(delta.y).abs
            val direction = delta / scale
            closest.updatedWith(direction):
              existing =>
                existing
                  .filter(current => (current - station).magnitude < delta.magnitude)
                  .orElse(Some(asteroid))
        .values

  private def bestStation(targets: Set[Pos]): Option[Pos] =
    targets.maxByOption(station => targets.visibleFrom(station).size)

  private def vaporized(station: Pos, targets: Set[Pos]): Iterator[Pos] =
    Iterator.unfold(targets -> Vector.empty[Pos]):
      case (remaining, queued) =>
        val nextQueue =
          if queued.nonEmpty then queued
          else remaining.visibleFrom(station).toVector.sortBy(laserAngle(station, _))

        nextQueue.headOption.map: asteroid =>
          asteroid -> ((remaining - asteroid) -> nextQueue.tail)

  override def part1(map: Input): EResult =
    val targets = asteroids(map)
    bestStation(targets)
      .map(station => targets.visibleFrom(station).size)
      .toRight(AOCError.RuntimeError("No asteroids in map"))

  override def part2(map: Input): EResult =
    val targets = asteroids(map)
    val result =
      for
        station <- bestStation(targets)
        asteroid <- vaporized(station, targets).drop(VaporizedTargetIndex).nextOption()
      yield asteroid.x * 100 + asteroid.y

    result.toRight(AOCError.RuntimeError("Fewer than 200 asteroids can be vaporized"))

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

@main def run(): Unit = Day10Rotating.runStandalone

//Year 2019 Day 10 rotating: Monitoring Station
//   === TEST: Large sample ===
// [V] Part 1: 210
// [V] Part 2: 802
//
//=== Running on Real Data ===
//Year 2019 Day 10 rotating: Monitoring Station
//     Parse : [ 3.81ms | 1024,00KB ]
// [V] Part 1: [ 25.4ms |   11,09MB ] -> 267
// [V] Part 2: [ 25.7ms |    7,55MB ] -> 1309
