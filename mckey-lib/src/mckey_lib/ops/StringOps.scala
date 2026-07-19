package mckey_lib.ops

import scala.collection.immutable.NumericRange

object StringOps:
  extension (s: String)
    def asBlocks: Vector[String] =
      s.replace("\r\n", "\n").replace('\r', '\n').split("\n{2,}").filterNot(_.isEmpty).toVector
    def asStrs: Vector[String] = s.linesIterator.filterNot(_.isEmpty).toVector
    @deprecated("Prefer Parser.ints / Parser.lines[Int] for fallible parsing", "mckey-lib")
    def asInts(sep: String = "\n"): Vector[Int] = s.split(java.util.regex.Pattern.quote(sep)).filterNot(_.isEmpty).map(_.toInt).toVector
    @deprecated("Prefer Parser.longs / Parser.lines[Long] for fallible parsing", "mckey-lib")
    def asLongs(sep: String = "\n"): Vector[Long] = s.split(java.util.regex.Pattern.quote(sep)).filterNot(_.isEmpty).map(_.toLong).toVector
    def asWords(sep: String = " "): Vector[String] = s.split(java.util.regex.Pattern.quote(sep)).filterNot(_.isEmpty).toVector
    def toIntRadix(radix: Int): Int = Integer.parseInt(s, radix)
    def toLongRadix(radix: Int): Long = java.lang.Long.parseLong(s, radix)
    def indicesOf(c: Char): Vector[Int] = s.indices.filter(s(_) == c).toVector
    def slicesFrom(starts: IterableOnce[Int]): Vector[String] =
      val positions = starts.iterator.toVector
      require(positions.nonEmpty, "Slice positions must not be empty")
      require(positions.head == 0, s"First slice position must be 0, got ${positions.head}")
      require(
        positions.zip(positions.tail).forall(_ < _),
        s"Slice positions must be strictly increasing: ${positions.mkString(", ")}"
      )
      require(
        positions.last <= s.length,
        s"Slice position ${positions.last} exceeds string length ${s.length}"
      )
      positions.zip(positions.tail :+ s.length).map(s.slice)

  // Usage: case s"Register A: ${I(a)}" =>
  object I:
    def unapply(s: String): Option[Int] = s.toIntOption

  object L:
    def unapply(s: String): Option[Long] = s.toLongOption

  object C:
    def unapply(string: String): Option[Char] = Option.when(string.length == 1)(string.head)

  object LR:
    def unapply(string: String): Option[NumericRange[Long]] = PartialFunction.condOpt(string):
      case s"${L(a)}-${L(b)}" => a to b

  def leftPad(l: Int, s: String, c: Char = '0'): String = List.fill(l - s.length)(c).mkString + s
  def hex2bin(hex: Char): String =
    val bin = Integer.parseInt(hex.toString, 16).toBinaryString
    leftPad(4, bin)
  def hex2bin(hex: String): String = hex.flatMap(hex2bin(_))
  def bin2dec(bin: String): Long = java.lang.Long.parseLong(bin, 2)
