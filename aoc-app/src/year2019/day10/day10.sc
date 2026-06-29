import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.{CharGrid, MapGrid}
import mckey_lib.ops.IntOps.gcd

val sample =
  """.#..#
    |.....
    |#####
    |....#
    |...##""".stripMargin

val map = MapGrid.fromGrid(CharGrid.fromString(sample), _ == '.')
val asteroids = map.allPos.toVector.sortBy(pos => (pos.y, pos.x))

def direction(from: Pos, to: Pos): Pos =
  val delta = to - from
  val scale = delta.x.gcd(delta.y).abs
  delta / scale

val visibleByStation =
  asteroids.map: station =>
    station -> asteroids
      .filterNot(_ == station)
      .map(direction(station, _))
      .toSet
      .size

visibleByStation.maxBy(_._2)

val visibilitySamples = List(
  ("Small sample",
    """.#..#
      |.....
      |#####
      |....#
      |...##""".stripMargin,
    8),
  ("Visibility sample 1",
    """......#.#.
      |#..#.#....
      |..#######.
      |.#.#.###..
      |.#..#.....
      |..#....#.#
      |#..#....#.
      |.##.#..###
      |##...#..#.
      |.#....####""".stripMargin,
    33),
  ("Visibility sample 2",
    """#.#...#.#.
      |.###....#.
      |.#....#...
      |##.#.#.#.#
      |....#.#.#.
      |.##..###.#
      |..#...##..
      |..##....##
      |......#...
      |.####.###.""".stripMargin,
    35),
  ("Visibility sample 3",
    """.#..#..###
      |####.###.#
      |....###.#.
      |..###.##.#
      |##.##.#.#.
      |....###..#
      |..#.#..#.#
      |#..#.#.###
      |.##...##.#
      |.....#.#..""".stripMargin,
    41)
)

def bestVisible(input: String): Int =
  val sampleMap = MapGrid.fromGrid(CharGrid.fromString(input), _ == '.')
  val sampleAsteroids = sampleMap.allPos.toVector.sortBy(pos => (pos.y, pos.x))
  sampleAsteroids.map: station =>
    sampleAsteroids
      .filterNot(_ == station)
      .map(direction(station, _))
      .toSet
      .size
  .max

visibilitySamples.map((name, sample, expected) => name -> (bestVisible(sample) == expected))
