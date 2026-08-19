package mckey_lib.parser

/** Non-whitespace token (`\\S+`), as in the AocParse RFC `Word` type. */
opaque type Word = String

object Word:
  def apply(s: String): Word = s
  def unapply(w: Word): Some[String] = Some(w)

  extension (w: Word)
    def value: String = w

  given Parse[Word] with
    def parseFrom(c: Cursor): Either[ParseError, Word] =
      c.takeWord().map(Word(_))

/** One physical line, including interior spaces. The terminator is consumed, not kept. */
opaque type Line = String

object Line:
  def apply(s: String): Line = s
  def unapply(l: Line): Some[String] = Some(l)

  extension (l: Line)
    def value: String = l

  given Parse[Line] with
    def parseFrom(c: Cursor): Either[ParseError, Line] =
      c.takeLine().map(Line(_))

/** Entire remaining fragment (does not trim). */
opaque type Rest = String

object Rest:
  def apply(s: String): Rest = s
  def unapply(r: Rest): Some[String] = Some(r)

  extension (r: Rest)
    def value: String = r

  given Parse[Rest] with
    def parseFrom(c: Cursor): Either[ParseError, Rest] =
      Right(Rest(c.takeRest()))

/** Digit characters → `List[Int]` (0–9). */
opaque type Digits = List[Int]

object Digits:
  def apply(ds: List[Int]): Digits = ds
  def unapply(d: Digits): Some[List[Int]] = Some(d)

  extension (d: Digits)
    def value: List[Int] = d
    def toList: List[Int] = d

  given Parse[Digits] with
    def parseFrom(c: Cursor): Either[ParseError, Digits] =
      val mark = c.absolutePos
      c.skipWs()
      var i = 0
      val out = List.newBuilder[Int]
      while i < c.remaining && c.charAt(i) >= '0' && c.charAt(i) <= '9' do
        out += c.charAt(i) - '0'
        i += 1
      val ds = out.result()
      if ds.isEmpty then
        val e = c.error("expected digits")
        c.restore(mark)
        Left(e)
      else
        c.advance(i)
        Right(Digits(ds))

/** `#` / `.` (and `1` / `0`) → `List[Boolean]` (`true` = `#` / `1`). */
opaque type Bits = List[Boolean]

object Bits:
  def apply(bs: List[Boolean]): Bits = bs
  def unapply(b: Bits): Some[List[Boolean]] = Some(b)

  extension (b: Bits)
    def value: List[Boolean] = b
    def toList: List[Boolean] = b

  given Parse[Bits] with
    def parseFrom(c: Cursor): Either[ParseError, Bits] =
      val mark = c.absolutePos
      c.skipWs()
      var i = 0
      val out = List.newBuilder[Boolean]
      var done = false
      while i < c.remaining && !done do
        c.charAt(i) match
          case '#' | '1' =>
            out += true
            i += 1
          case '.' | '0' =>
            out += false
            i += 1
          case _ => done = true
      val bs = out.result()
      if bs.isEmpty then
        val e = c.error("expected bits (#. or 10)")
        c.restore(mark)
        Left(e)
      else
        c.advance(i)
        Right(Bits(bs))
