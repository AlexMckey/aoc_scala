import mckey_lib.geometry.grid.Dir.*
import mckey_lib.geometry.grid.{Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.traverse.BFS

type Region = Set[Pos]

val input =
  """AAAA
    |BBCD
    |BBCC
    |EEEC""".stripMargin

val grid = CharGrid.fromString(input)
val neighbors = grid.near(Dirs.Axis)((g, from, to) => g(from) == g(to))
val regions = BFS.components(grid.allPos.toSet)(neighbors)

extension (region: Region)
  def perimeter: Int =
    region.toList.map: pos =>
      Dirs.Axis.count(dir => !region(pos.toDir(dir)))
    .sum

  def sides: Int =
    region.toList.map: pos =>
      Dirs.Axis.count: dir =>
        !region(pos.toDir(dir)) &&
          (!region(pos.toDir(dir.rotR)) || region(pos.toDir(dir.rotR45)))
    .sum

val areasAndFences =
  regions.map(region => grid(region.head) -> region.size -> region.perimeter -> region.sides)

val part1 = regions.map(region => region.size * region.perimeter).sum
val part2 = regions.map(region => region.size * region.sides).sum
