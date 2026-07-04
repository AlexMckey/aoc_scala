import mckey_lib.geometry.grid.Dirs
import mckey_lib.grid.CharGrid

val sampleInput =
  """MMMSXXMASM
    |MSAMXMSMSA
    |AMXSXMAAMM
    |MSAMASMSMX
    |XMASAMXAMM
    |XXAMMXXAMA
    |SMSMSASXSS
    |SAXAMASAAA
    |MAMMMXMMMM
    |MXMXAXMASX""".stripMargin

val grid = CharGrid.fromString(sampleInput)

val xmasCount =
  grid
    .allPosOf('X')
    .map: start =>
      Dirs.All.count: dir =>
        start.goDir(dir).take(4).flatMap(grid.get).mkString == "XMAS"
    .sum

assert(xmasCount == 18)

val xMasCorners = Set("SMMS", "MMSS", "MSSM", "SSMM")
val xMasCount =
  grid
    .allPosOf('A')
    .map: center =>
      Dirs.Diag.map(dir => center.toDir(dir)).flatMap(grid.get).mkString
    .count(xMasCorners.contains)

assert(xMasCount == 9)
