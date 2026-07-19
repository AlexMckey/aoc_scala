import mckey_lib.aoc_sol.{AOCError, toEResult}
import mckey_lib.parser.{Parser, given}

val basicParserExamples = {
  println("=== Product and tuple parsing ===")

  case class Point(x: Int, y: Int)
  type LabeledSegment = (from: Int, to: Int, label: String)

  val pointParser = Parser.splitAs[Point](",")
  val segmentParser = Parser.splitAs[LabeledSegment](",")

  println(pointParser.parse("3, 7"))
  println(pointParser.parse("3, abc"))

  val segment = segmentParser.parse("10, 20, edge")
  println(segment)
  println(segment.map(_.from))
  println(segment.map(_.label))

  println("\n=== Regex parsing ===")

  case class Rule(src: String, amount: Int, dst: String)
  val ruleParser = Parser.matchedAs[Rule]("""(\w+)\s*(-?\d+)->\s*(\w+)""".r)

  println(ruleParser.parse("foo -42-> bar"))
  println(ruleParser.parse("does not match"))

  println("\n=== Lines, blocks, and number extraction ===")

  case class Item(name: String, count: Int, price: Double)
  val items =
    """apple, 5, 1.20
      |banana, 3, 0.80
      |cherry, 12, 2.50""".stripMargin

  println(Parser.lines(using Parser.splitAs[Item](",")).parse(items))

  val matrices =
    """1,2,3
      |4,5,6
      |
      |7,8,9
      |10,11,12""".stripMargin

  println(Parser.blocks(using Parser.ints).parse(matrices))

  given Parser[List[List[Int]]] =
    Parser.lines(using Parser.splitSeq[Int](","))
  println(Parser.blocks[List[List[Int]]].parse(matrices))

  println(Parser.ints.parse("pos=<-3, 10, 7>, r=42"))
  println(Parser.longs.parse("seed: 79 14 55 13"))

  println("\n=== Error paths and AoC error conversion ===")

  case class Vec3(x: Int, y: Int, z: Int)
  val vecParser = Parser.splitAs[Vec3](",")

  println(Parser.lines(using vecParser).parse("1,2,3\n4,oops,6\n7,8,9"))
  println(vecParser.parse("1, 2"))
  println(vecParser.parse("1, 2, 3, 4"))

  def solve(input: String): Either[AOCError, Int] =
    for
      points <- Parser.lines(using pointParser).parse(input).toEResult
    yield points.map(point => point.x + point.y).sum

  println(solve("1,2\n3,4\n5,6"))
  println(solve("1,2\nBAD,4\n5,6"))
}
