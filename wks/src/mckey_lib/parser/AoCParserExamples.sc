import mckey_lib.parser.Parser
import Parser.{*, given}

val aocParserExamples = {
  println("=== Tuple fields and number extraction ===")

  val tupleParser = Parser.splitAs[(Int, Char, String)](" +")
  println(tupleParser.parse("-5 F sample"))
  println(tupleParser.parse("-5  F  sample"))
  println(tupleParser.parse("-5 FF sample"))

  val coordinateInput =
    "Sensor at x=2345, y=-104443: closest beacon is at x=15, y=0"
  println(Parser.ints.parse(coordinateInput))
  println(Parser.longs.parse(coordinateInput))

  println("\n=== Nested AoC input model ===")

  case class MapRecord(destinationStart: Long, sourceStart: Long, length: Long)
  case class DecodeMap(from: String, to: String, mappings: List[MapRecord])
  type Almanac = (List[Long], List[DecodeMap])

  given longListParser: Parser[List[Long]] = Parser.longs
  given mapRecordParser: Parser[MapRecord] = Parser.splitAs[MapRecord](" ")
  given mapRecordListParser: Parser[List[MapRecord]] = Parser.lines[MapRecord]
  given decodeMapParser: Parser[DecodeMap] =
    Parser.matchedAs("""(?s)(.+)-to-(.+) map:\n(.+)""".r)
  given decodeMapListParser: Parser[List[DecodeMap]] = Parser.blocks[DecodeMap]
  given almanacParser: Parser[Almanac] =
    Parser.matchedAs("""(?s)seeds: ([^\n]+)\n\n(.+)""".r)

  val almanacInput =
    """seeds: 79 14 55 13
      |
      |seed-to-soil map:
      |50 98 2
      |52 50 48
      |
      |soil-to-fertilizer map:
      |0 15 37
      |37 52 2""".stripMargin

  summon[Parser[Almanac]].parse(almanacInput) match
    case Right((seeds, maps)) =>
      println(s"Seeds: $seeds")
      println(s"Map count: ${maps.size}")
      println(s"First map: ${maps.head}")
    case Left(error) =>
      println(error)

  println("\n=== Alternative command shapes ===")

  enum ReactorCommand:
    case Toggle(x: Int, y: Int)
    case TurnOn(xStart: Int, xEnd: Int, yStart: Int, yEnd: Int)

  val toggleParser =
    Parser.matchedAs[ReactorCommand.Toggle]("""toggle x=(\d+), y=(\d+)""".r)
  val turnOnParser =
    Parser.matchedAs[ReactorCommand.TurnOn](
      """turn on x=(\d+)\.\.(\d+), y=(\d+)\.\.(\d+)""".r
    )

  given reactorCommandParser: Parser[ReactorCommand] = toggleParser or turnOnParser

  val commandInput =
    """toggle x=10, y=20
      |turn on x=5..12, y=9..10
      |toggle x=100, y=50""".stripMargin

  println(Parser.lines[ReactorCommand].parse(commandInput))

  println("\n=== Nested error tracing ===")

  val invalidAlmanac =
    """seeds: 79 14 55 13
      |
      |seed-to-soil map:
      |50 98 2
      |52 50 48
      |
      |soil-to-fertilizer map:
      |X 15 37
      |37 52 2""".stripMargin

  println(summon[Parser[Almanac]].parse(invalidAlmanac))
}
