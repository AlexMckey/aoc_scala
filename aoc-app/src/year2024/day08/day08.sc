import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.CharGrid

val sampleInput =
  """............
    |........0...
    |.....0......
    |.......0....
    |....0.......
    |......A.....
    |............
    |............
    |........A...
    |.........A..
    |............
    |............""".stripMargin

val grid = CharGrid.fromString(sampleInput)

def antennaGroups(grid: CharGrid): Iterable[Vector[Pos]] =
  grid.iterator
    .collect { case (pos, frequency) if frequency != '.' => frequency -> pos }
    .toVector
    .groupMap(_._1)(_._2)
    .values

def pairAntinodes(grid: CharGrid, a: Pos, b: Pos): Iterator[Pos] =
  val delta = b - a
  Iterator(a - delta, b + delta).filter(grid.contains)

def resonantAntinodes(grid: CharGrid, a: Pos, b: Pos): Iterator[Pos] =
  val delta = b - a
  Iterator.iterate(a)(_ - delta).takeWhile(grid.contains) ++
    Iterator.iterate(b)(_ + delta).takeWhile(grid.contains)

def antinodeCount(
    grid: CharGrid,
    findAntinodes: (CharGrid, Pos, Pos) => Iterator[Pos]
): Int =
  antennaGroups(grid)
    .iterator
    .flatMap: positions =>
      positions.combinations(2).flatMap:
        case Vector(a, b) => findAntinodes(grid, a, b)
        case _            => Iterator.empty
    .toSet
    .size

val part1 = antinodeCount(grid, pairAntinodes)
val part2 = antinodeCount(grid, resonantAntinodes)

assert(part1 == 14)
assert(part2 == 34)
