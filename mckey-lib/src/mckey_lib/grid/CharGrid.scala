package mckey_lib.grid

import mckey_lib.geometry.grid.*

type CharGrid = Grid[Char]

object CharGrid:

  def fromLines(lines: Seq[String]): CharGrid =
    Grid.fromRows(lines.map(_.toVector))

  def fromString(input: String): CharGrid =
    if input.isEmpty then Grid.empty
    else fromLines(input.linesIterator.toVector)

extension (grid: CharGrid)

  def asString: String = grid.mkString()
