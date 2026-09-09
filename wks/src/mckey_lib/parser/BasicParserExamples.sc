import mckey_lib.aoc_sol.{AOCError, toEResult}
import mckey_lib.parser.{Parse, Word, fmt}

val basicParserExamples = {
  println("=== Product and tuple parsing ===")

  @fmt("{x},{y}")
  case class Point(x: Int, y: Int) derives Parse

  @fmt("{from}, {to}, {label}")
  case class LabeledSegment(from: Int, to: Int, label: Word) derives Parse

  println(summon[Parse[Point]].parse("3,7"))
  println(summon[Parse[Point]].parse("3,abc"))

  val segment = summon[Parse[LabeledSegment]].parse("10, 20, edge")
  println(segment)
  println(segment.map(_.from))
  println(segment.map(_.label.value))

  println("\n=== Regex extraction ===")

  @fmt("{src} {amount}-> {dst}")
  case class Rule(src: Word, amount: Int, dst: Word) derives Parse

  println(summon[Parse[Rule]].parse("foo -42-> bar"))
  println(summon[Parse[Rule]].parse("does not match"))
  println(Parse.extract[Int]("""-?\d+""".r).parse("pos=<-3, 10, 7>, r=42"))

  println("\n=== Anchored regex leaves ===")

  val hex = Parse.regex("[0-9a-fA-F]+".r, "hex")
  println(hex.parse("dead"))
  println(hex.parseFrom(mckey_lib.parser.Cursor("zzdead")))
  println(Parse.lit("0x").thenKeep(hex).parse("0xff"))
  val wire = Parse.regex("x\\d{2}".r, "wire")
  println(wire.parse("x00"))
  val turn = Parse.regex("[LR]\\d+".r, "turn").validate: s =>
    s.tail.toIntOption
      .map(n => if s.head == 'L' then -n else n)
      .toRight("invalid turn")
  println(turn.parse("L12"))
  println(turn.parse("R4"))

  println("\n=== Lines, blocks, and number extraction ===")

  @fmt("{name}, {count}, {price}")
  case class Item(name: Word, count: Int, price: Double) derives Parse

  val items =
    """apple, 5, 1.20
      |banana, 3, 0.80
      |cherry, 12, 2.50""".stripMargin

  println(summon[Parse[List[Item]]].parse(items))

  val matrices =
    """1,2,3
      |4,5,6
      |
      |7,8,9
      |10,11,12""".stripMargin

  println(Parse.ints.blocks.parse(matrices))
  println(summon[Parse[List[List[Int]]]].parse(matrices))

  println(Parse.ints.parse("pos=<-3, 10, 7>, r=42"))
  println(Parse.longs.parse("seed: 79 14 55 13"))

  println("\n=== Error paths and AoC error conversion ===")

  @fmt("{x},{y},{z}")
  case class Vec3(x: Int, y: Int, z: Int) derives Parse

  println(summon[Parse[List[Vec3]]].parse("1,2,3\n4,oops,6\n7,8,9"))
  println(summon[Parse[Vec3]].parse("1,2"))
  println(summon[Parse[Vec3]].parse("1,2,3,4"))

  def solve(input: String): Either[AOCError, Int] =
    for
      points <- summon[Parse[List[Point]]].parse(input).toEResult
    yield points.map(point => point.x + point.y).sum

  println(solve("1,2\n3,4\n5,6"))
  println(solve("1,2\nBAD,4\n5,6"))
}
