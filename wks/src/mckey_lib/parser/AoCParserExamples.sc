import mckey_lib.parser.{Parse, Word, fmt}

enum ReactorCommand derives Parse:
  @fmt("toggle x={x}, y={y}")
  case Toggle(x: Int, y: Int)
  @fmt("turn on x={xStart}..{xEnd}, y={yStart}..{yEnd}")
  case TurnOn(xStart: Int, xEnd: Int, yStart: Int, yEnd: Int)

val aocParserExamples = {
  println("=== Tuple fields and number extraction ===")

  @fmt("{n} {ch} {w}")
  case class Triple(n: Int, ch: Char, w: Word) derives Parse

  println(summon[Parse[Triple]].parse("-5 F sample"))
  println(summon[Parse[Triple]].parse("-5  F  sample"))
  println(summon[Parse[Triple]].parse("-5 FF sample"))

  val coordinateInput =
    "Sensor at x=2345, y=-104443: closest beacon is at x=15, y=0"
  println(Parse.ints.parse(coordinateInput))
  println(Parse.longs.parse(coordinateInput))

  println("\n=== Nested AoC input model ===")

  @fmt("{destinationStart} {sourceStart} {length}")
  case class MapRecord(destinationStart: Long, sourceStart: Long, length: Long) derives Parse

  @fmt("{from}-to-{to} map:\n{mappings:line}")
  case class DecodeMap(from: Word, to: Word, mappings: List[MapRecord]) derives Parse

  @fmt("seeds: {seeds:hws}\n\n{maps:blocks}")
  case class Almanac(seeds: List[Long], maps: List[DecodeMap]) derives Parse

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

  summon[Parse[Almanac]].parse(almanacInput) match
    case Right(almanac) =>
      println(s"Seeds: ${almanac.seeds}")
      println(s"Map count: ${almanac.maps.size}")
      println(s"First map: ${almanac.maps.head}")
    case Left(error) =>
      println(error)

  println("\n=== Alternative command shapes ===")

  val commandInput =
    """toggle x=10, y=20
      |turn on x=5..12, y=9..10
      |toggle x=100, y=50""".stripMargin

  println(summon[Parse[List[ReactorCommand]]].parse(commandInput))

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

  println(summon[Parse[Almanac]].parse(invalidAlmanac))
}
