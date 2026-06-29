import mckey_lib.intervals.IntervalSet
import mckey_lib.parser.Parser

type FreshIdRange = (Long, Long)

case class CafeteriaInput(freshIdRanges: List[FreshIdRange], ids: List[Long])

given Parser[FreshIdRange] = Parser.splitAs[FreshIdRange]("-")

given freshIdRangeLines: Parser[List[FreshIdRange]] = Parser.lines[FreshIdRange]
given idLines: Parser[List[Long]] = Parser.lines[Long]
given Parser[CafeteriaInput] = Parser.blocksAs[CafeteriaInput]

val sample =
  """3-5
    |10-14
    |16-20
    |12-18
    |
    |1
    |5
    |8
    |11
    |17
    |32""".stripMargin

val input = summon[Parser[CafeteriaInput]].parse(sample)
  .fold(error => throw IllegalArgumentException(error.toString), identity)

val freshIds = IntervalSet.fromRanges(input.freshIdRanges*)

input.ids.map(freshIds.contains)
input.ids.count(freshIds.contains)
freshIds.size
freshIds.lengthBig
