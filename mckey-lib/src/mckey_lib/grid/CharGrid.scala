package mckey_lib.grid

import mckey_lib.geometry.grid.*
import mckey_lib.parser.{Parser, ParserError}

type CharGrid = Grid[Char]

object CharGrid:

  def fromLines(lines: Seq[String]): CharGrid =
    Grid.fromRows(lines.map(_.toVector))

  def fromString(input: String): CharGrid =
    if input.isEmpty then Grid.empty
    else fromLines(input.linesIterator.toVector)

  given parser: Parser[CharGrid] = input =>
    val lines = input.linesIterator.toVector
    if lines.isEmpty then Right(Grid.empty)
    else
      val widths = lines.map(_.length)
      if widths.distinct.size == 1 then Right(fromLines(lines))
      else Left(ParserError(s"Grid rows must have equal widths: ${widths.mkString(", ")}"))

extension (grid: CharGrid)

  def asString: String = grid.mkString()
