package mckey_lib.parser

import scala.reflect.ClassTag
import scala.util.matching.Regex

/** Result of [[Parse.parse]] — success or a [[ParseError]]. */
type Parsed[A] = Either[ParseError, A]

/** Declarative AoC input parsing.
  *
  * Four user-facing layers; combinators + cursor windows are the only runtime:
  *
  * | Layer | How | Role |
  * |-------|-----|------|
  * | **1** | type-driven givens + separator ladder | `List[Int]`, `List[(Int,Int)]`, … |
  * | **2** | `@fmt` + `derives Parse` | expands into Layer 3 |
  * | **3** | combinators on [[Parse]] | `sepBy`, `lines`, `blocks`, `many`, `opt` |
  * | **4** | domain givens next to the type | `Dir`, `Pos`, `Grid[Char]` |
  */
trait Parse[A]:
  self =>
  def parseFrom(c: Cursor): Either[ParseError, A]

  /** Parse a complete fragment (trailing whitespace allowed). */
  def parse(input: String): Parsed[A] =
    val c = Cursor(input)
    for
      v <- parseFrom(c)
      _ <- c.expectEnd()
    yield v

  def map[B](f: A => B): Parse[B] =
    c => self.parseFrom(c).map(f)

  def emap[B](f: A => Either[ParseError, B]): Parse[B] =
    c => self.parseFrom(c).flatMap(f)

  /** Prefer this parser; if it fails without consuming input, try `other`. */
  def |(other: Parse[A]): Parse[A] =
    Parse.either(self, other)

  def sepBy(spec: String): Parse[List[A]] =
    Parse.sepBy(self, spec)

  def sepBy(spec: String, dropEmpty: Boolean): Parse[List[A]] =
    Parse.sepBy(self, spec, dropEmpty)

  def sepBy1(spec: String): Parse[List[A]] =
    Parse.sepBy1(self, spec)

  def sepBy1(spec: String, dropEmpty: Boolean): Parse[List[A]] =
    Parse.sepBy1(self, spec, dropEmpty)

  def many: Parse[List[A]] =
    Parse.many(self)

  def many1: Parse[List[A]] =
    Parse.many1(self)

  def opt: Parse[Option[A]] =
    Parse.opt(self)

  def lines: Parse[List[A]] =
    Parse.lines(using self)

  def lines1: Parse[List[A]] =
    Parse.lines1(using self)

  def blocks: Parse[List[A]] =
    Parse.blocks(using self)

  def blocks1: Parse[List[A]] =
    Parse.blocks1(using self)

object Parse:
  def from[A](f: Cursor => Either[ParseError, A]): Parse[A] = f(_)

  def whole[A](f: String => Either[ParseError, A]): Parse[A] =
    from(c => f(c.takeRest()))

  /** Total fragment parser for valid puzzle input — no error branch. */
  def total[A](f: String => A): Parse[A] =
    whole(s => Right(f(s)))

  def pure[A](a: A): Parse[A] =
    from(_ => Right(a))

  // ---------------------------------------------------------------------------
  // Leaves
  // ---------------------------------------------------------------------------

  private def isAsciiDigit(ch: Char): Boolean = ch >= '0' && ch <= '9'

  private def parseSignedIntegral[A](
      c: Cursor,
      label: String,
      convert: String => Option[A]
  ): Either[ParseError, A] =
    val mark = c.absolutePos
    c.skipWs()
    if c.isEmpty then
      val e = c.error(s"expected $label")
      c.restore(mark)
      Left(e)
    else
      var end = 0
      val first = c.charAt(0)
      if first == '+' || first == '-' then end = 1
      val startDigits = end
      while end < c.remaining && isAsciiDigit(c.charAt(end)) do end += 1
      if end == startDigits then
        val e = c.error(s"expected $label, got ${Cursor.preview(c.peek(8), 8)}")
        c.restore(mark)
        Left(e)
      else
        val token = c.sliceString(0, end)
        convert(token) match
          case Some(v) =>
            c.advance(end)
            Right(v)
          case None =>
            Left(c.error(s"invalid $label: $token"))

  /** Sign, digits, optional fraction, optional exponent. Stops before the next delimiter. */
  private def parseDoubleToken(c: Cursor): Either[ParseError, Double] =
    val mark = c.absolutePos
    c.skipWs()
    if c.isEmpty then
      val e = c.error("expected Double")
      c.restore(mark)
      Left(e)
    else
      var end = 0
      val first = c.charAt(0)
      if first == '+' || first == '-' then end = 1
      val startMantissa = end
      while end < c.remaining && isAsciiDigit(c.charAt(end)) do end += 1
      if end < c.remaining && c.charAt(end) == '.' then
        end += 1
        while end < c.remaining && isAsciiDigit(c.charAt(end)) do end += 1
      if end == startMantissa || (end == startMantissa + 1 && c.charAt(startMantissa) == '.') then
        val e = c.error(s"expected Double, got ${Cursor.preview(c.peek(8), 8)}")
        c.restore(mark)
        Left(e)
      else
        if end < c.remaining && (c.charAt(end) == 'e' || c.charAt(end) == 'E') then
          val expMark = end
          end += 1
          if end < c.remaining && (c.charAt(end) == '+' || c.charAt(end) == '-') then end += 1
          val expDigits = end
          while end < c.remaining && isAsciiDigit(c.charAt(end)) do end += 1
          if end == expDigits then end = expMark
        val token = c.sliceString(0, end)
        token.toDoubleOption match
          case Some(v) =>
            c.advance(end)
            Right(v)
          case None =>
            Left(c.error(s"invalid Double: $token"))

  given Parse[Int] with
    def parseFrom(c: Cursor): Either[ParseError, Int] =
      parseSignedIntegral(c, "Int", _.toIntOption)

  given Parse[Long] with
    def parseFrom(c: Cursor): Either[ParseError, Long] =
      parseSignedIntegral(c, "Long", _.toLongOption)

  given Parse[Double] with
    def parseFrom(c: Cursor): Either[ParseError, Double] =
      parseDoubleToken(c)

  given Parse[BigInt] with
    def parseFrom(c: Cursor): Either[ParseError, BigInt] =
      parseSignedIntegral(c, "BigInt", s => try Some(BigInt(s)) catch case _: NumberFormatException => None)

  given Parse[Char] with
    def parseFrom(c: Cursor): Either[ParseError, Char] =
      val mark = c.absolutePos
      c.skipHSpace()
      if c.isEmpty then
        val e = c.error("expected char")
        c.restore(mark)
        Left(e)
      else
        val ch = c.charAt(0)
        c.advance(1)
        Right(ch)

  given Parse[Boolean] with
    def parseFrom(c: Cursor): Either[ParseError, Boolean] =
      val mark = c.absolutePos
      c.skipWs()
      c.takeWordHere() match
        case Left(e) =>
          c.restore(mark)
          Left(e)
        case Right(token) =>
          token.toLowerCase match
            case "true" | "1"  => Right(true)
            case "false" | "0" => Right(false)
            case _ =>
              c.restore(mark)
              Left(c.error(s"expected bool, got ${Cursor.preview(token)}"))

  given Parse[Unit] with
    def parseFrom(c: Cursor): Either[ParseError, Unit] =
      c.skipWs()
      Right(())

  // ---------------------------------------------------------------------------
  // Layer 1 — separator ladder + collection / product givens
  // ---------------------------------------------------------------------------

  /** Strongest-to-weakest separators for type-driven `List[A]` parsing. */
  val SeparatorLadder: List[String] = Sep.Ladder.map(_.key)

  def chooseSeparator(s: String): String =
    val core = Sep.stripTrailingLFs(Cursor.normalizeNewlines(s))
    Sep.choose(core).key

  /** Debug helper: which ladder separator Layer 1 would pick, and why. */
  def explainSeparator(input: String): String =
    val core = Sep.stripTrailingLFs(Cursor.normalizeNewlines(input))
    val selected = Sep.choose(core)
    val present = Sep.Ladder.filter:
      case Sep.Ws            => core.exists(_.isWhitespace)
      case Sep.Newline(_)    => core.contains("\n")
      case Sep.Blank(_)      => core.contains("\n\n")
      case Sep.Exact(v, _)   => core.contains(v)
      case Sep.Glued         => false
    val shown = present.map(s => Cursor.preview(s.key))
    s"selected separator: ${Cursor.preview(selected.key)}\ncandidates found: [${shown.mkString(", ")}]"

  private def ladderHint(sep: Sep): String =
    s"separator ${Cursor.preview(sep.key)} was selected by Layer 1; consider List[List[_]] / List[(_, _)] or explicit .sepBy(...)"

  private def parseWindow[A](origin: String, lo: Int, hi: Int, p: Parse[A]): Either[ParseError, A] =
    val sub = new Cursor(origin, lo, hi)
    for
      v <- p.parseFrom(sub)
      _ <- sub.expectEnd()
    yield v

  private def collectWindows[A](
      origin: String,
      ranges: List[(Int, Int)],
      p: Parse[A],
      path: Int => String
  ): Either[ParseError, List[A]] =
    val out = List.newBuilder[A]
    var i = 0
    val it = ranges.iterator
    while it.hasNext do
      val (lo, hi) = it.next()
      parseWindow(origin, lo, hi, p).left.map(_.inField(path(i))) match
        case Left(e)  => return Left(e)
        case Right(v) => out += v
      i += 1
    Right(out.result())

  private def listFromLadder[A](using p: Parse[A]): Parse[List[A]] =
    from: c =>
      val start = c.absolutePos
      val end = c.limit
      val coreEnd = Sep.stripTrailingLFs(c.origin, start, end)
      if coreEnd == start then
        c.advanceToEnd()
        Right(Nil)
      else
        val core = c.origin.substring(start, coreEnd)
        val sep = Sep.choose(core)
        val ranges = Sep.splitRanges(c.origin, start, coreEnd, sep)
        collectWindows(c.origin, ranges, p, i => s"[$i]") match
          case Right(xs) =>
            c.advanceToEnd()
            Right(xs)
          case Left(e) =>
            Left(e.copy(message = s"${e.message}; ${ladderHint(sep)}"))

  given [A](using p: Parse[A]): Parse[List[A]] = listFromLadder

  given [A](using p: Parse[A]): Parse[Vector[A]] =
    summon[Parse[List[A]]].map(_.toVector)

  given [A](using p: Parse[A], ct: ClassTag[A]): Parse[Array[A]] =
    summon[Parse[List[A]]].map(_.toArray)

  given [A](using p: Parse[A]): Parse[Set[A]] =
    summon[Parse[List[A]]].map(_.toSet)

  private def expectWs(c: Cursor): Either[ParseError, Unit] =
    val before = c.absolutePos
    c.skipWs()
    if c.absolutePos == before then Left(c.error("expected whitespace"))
    else Right(())

  given [A, B](using pa: Parse[A], pb: Parse[B]): Parse[(A, B)] with
    def parseFrom(c: Cursor): Either[ParseError, (A, B)] =
      for
        a <- pa.parseFrom(c)
        _ <- expectWs(c)
        b <- pb.parseFrom(c)
      yield (a, b)

  given [A, B, C](using pa: Parse[A], pb: Parse[B], pc: Parse[C]): Parse[(A, B, C)] with
    def parseFrom(c: Cursor): Either[ParseError, (A, B, C)] =
      for
        a  <- pa.parseFrom(c)
        _  <- expectWs(c)
        b  <- pb.parseFrom(c)
        _  <- expectWs(c)
        c0 <- pc.parseFrom(c)
      yield (a, b, c0)

  given [A, B, C, D](using
      pa: Parse[A],
      pb: Parse[B],
      pc: Parse[C],
      pd: Parse[D]
  ): Parse[(A, B, C, D)] with
    def parseFrom(c: Cursor): Either[ParseError, (A, B, C, D)] =
      for
        a  <- pa.parseFrom(c)
        _  <- expectWs(c)
        b  <- pb.parseFrom(c)
        _  <- expectWs(c)
        c0 <- pc.parseFrom(c)
        _  <- expectWs(c)
        d  <- pd.parseFrom(c)
      yield (a, b, c0, d)

  given [A](using p: Parse[A]): Parse[Option[A]] with
    def parseFrom(c: Cursor): Either[ParseError, Option[A]] =
      val mark = c.absolutePos
      p.parseFrom(c) match
        case Right(v)                         => Right(Some(v))
        case Left(_) if c.absolutePos == mark => Right(None)
        case Left(e)                          => Left(e)

  // ---------------------------------------------------------------------------
  // Layer 2 — derivation entry
  // ---------------------------------------------------------------------------

  inline def derived[A]: Parse[A] = ${ ParseDerive.derivedImpl[A] }

  // ---------------------------------------------------------------------------
  // Layer 3 — combinators
  // ---------------------------------------------------------------------------

  def field[A](name: String, p: Parse[A]): Parse[A] =
    c => p.parseFrom(c).left.map(_.inField(name))

  def softWs: Parse[Unit] =
    from: c =>
      c.skipWs()
      Right(())

  /** Template literal: pure whitespace matches one-or-more ws; a newline run
    * requires at least as many newlines as the template (after CRLF normalize).
    */
  def lit(s: String): Parse[Unit] =
    from: c =>
      if s.isEmpty then Right(())
      else if s.forall(_.isWhitespace) then
        val needNewlines = s.count(_ == '\n')
        val before = c.absolutePos
        c.skipWs()
        if needNewlines > 0 then
          val got = c.origin.substring(before, c.absolutePos).count(_ == '\n')
          if got >= needNewlines then Right(())
          else Left(c.error(s"expected whitespace ${Cursor.preview(s)}"))
        else if c.absolutePos == before then Left(c.error("expected whitespace"))
        else Right(())
      else c.expectLiteral(s)

  def valueUntil[A](stop: String)(using p: Parse[A]): Parse[A] =
    from: c =>
      for
        frag <- c.takeUntilWindow(stop)
        v    <- p.parseFrom(frag)
        _    <- frag.expectEnd()
      yield v

  def sepUntil[A](spec: String, stop: String)(using p: Parse[A]): Parse[List[A]] =
    from: c =>
      for
        frag <- c.takeUntilWindow(stop)
        xs   <- Parse.sepBy(p, spec).parseFrom(frag)
        _    <- frag.expectEnd()
      yield xs

  def sepBy[A](p: Parse[A], spec: String): Parse[List[A]] =
    sepBySep(p, parseSep(spec))

  def sepBy[A](p: Parse[A], spec: String, dropEmpty: Boolean): Parse[List[A]] =
    sepBySep(p, parseSep(spec).withDropEmpty(dropEmpty))

  def sepBy1[A](p: Parse[A], spec: String): Parse[List[A]] =
    sepBy1Sep(p, parseSep(spec))

  def sepBy1[A](p: Parse[A], spec: String, dropEmpty: Boolean): Parse[List[A]] =
    sepBy1Sep(p, parseSep(spec).withDropEmpty(dropEmpty))

  private def parseSep(spec: String): Sep =
    Sep.parseSpec(spec) match
      case Right(sep) => sep
      case Left(_)    => Sep.Exact(spec)

  private def sepBy1Sep[A](p: Parse[A], sep: Sep): Parse[List[A]] =
    from: c =>
      sepBySep(p, sep).parseFrom(c).flatMap:
        case Nil => Left(c.error("expected at least one element"))
        case xs  => Right(xs)

  private def sepBySep[A](p: Parse[A], sep: Sep): Parse[List[A]] =
    sep match
      case Sep.Glued => glued(p)
      case _ =>
        from: c =>
          splitAndCollect(c, sep, i => s"[$i]")(using p)

  /** Repeat `p`, skipping any whitespace between items, until the window ends. */
  def glued[A](p: Parse[A]): Parse[List[A]] =
    from: c =>
      val out = List.newBuilder[A]
      var i = 0
      var continue = true
      var err: Option[ParseError] = None
      while continue && !c.isEmpty do
        val beforeSkip = c.absolutePos
        c.skipWs()
        if c.isEmpty then continue = false
        else
          val mark = c.absolutePos
          p.parseFrom(c) match
            case Right(v) if c.absolutePos == mark =>
              c.restore(beforeSkip)
              continue = false
            case Right(v) =>
              out += v
              i += 1
            case Left(e) =>
              if c.absolutePos == mark then c.restore(beforeSkip)
              err = Some(e.inField(s"[$i]"))
              continue = false
      err match
        case Some(e) => Left(e)
        case None    => Right(out.result())

  private def splitAndCollect[A](
      c: Cursor,
      sep: Sep,
      path: Int => String
  )(using p: Parse[A]): Either[ParseError, List[A]] =
    val start = c.absolutePos
    val end = c.limit
    val coreEnd = Sep.stripTrailingLFs(c.origin, start, end)
    val ranges = Sep.splitRanges(c.origin, start, coreEnd, sep)
    collectWindows(c.origin, ranges, p, path) match
      case Right(xs) =>
        c.advanceToEnd()
        Right(xs)
      case Left(e) =>
        c.restore(start)
        Left(e)

  def lines[A](using p: Parse[A]): Parse[List[A]] =
    from(c => splitAndCollect(c, Sep.Newline(dropEmpty = true), i => s"line[$i]"))

  def lines1[A](using p: Parse[A]): Parse[List[A]] =
    from: c =>
      lines.parseFrom(c).flatMap:
        case Nil => Left(c.error("expected at least one line"))
        case xs  => Right(xs)

  def blocks[A](using p: Parse[A]): Parse[List[A]] =
    from(c => splitAndCollect(c, Sep.Blank(dropEmpty = true), i => s"block[$i]"))

  def blocks1[A](using p: Parse[A]): Parse[List[A]] =
    from: c =>
      blocks.parseFrom(c).flatMap:
        case Nil => Left(c.error("expected at least one block"))
        case xs  => Right(xs)

  def many[A](p: Parse[A]): Parse[List[A]] =
    from: c =>
      val out = List.newBuilder[A]
      var continue = true
      var err: Option[ParseError] = None
      while continue && !c.isEmpty do
        val mark = c.absolutePos
        p.parseFrom(c) match
          case Right(v) if c.absolutePos == mark =>
            continue = false
          case Right(v) =>
            out += v
          case Left(e) =>
            if c.absolutePos == mark then continue = false
            else
              err = Some(e)
              continue = false
      err match
        case Some(e) => Left(e)
        case None    => Right(out.result())

  def many1[A](p: Parse[A]): Parse[List[A]] =
    from: c =>
      many(p).parseFrom(c).flatMap:
        case Nil => Left(c.error("expected at least one element"))
        case xs  => Right(xs)

  def opt[A](p: Parse[A]): Parse[Option[A]] =
    from: c =>
      val mark = c.absolutePos
      p.parseFrom(c) match
        case Right(v)                         => Right(Some(v))
        case Left(_) if c.absolutePos == mark => Right(None)
        case Left(e)                          => Left(e)

  /** Prefer `left`; if it fails without consuming a token, try `right`. */
  def either[A](left: Parse[A], right: Parse[A]): Parse[A] =
    from: c =>
      val mark = c.absolutePos
      left.parseFrom(c) match
        case Right(v) => Right(v)
        case Left(e1) =>
          if c.absolutePos != mark then Left(e1)
          else
            right.parseFrom(c) match
              case Right(v)  => Right(v)
              case Left(e2) => Left(mergeErrors(e1, e2))

  private def stripExpected(msg: String): String =
    val prefix = "expected "
    if msg.startsWith(prefix) then msg.substring(prefix.length) else msg

  private def mergeErrors(e1: ParseError, e2: ParseError): ParseError =
    val further =
      if e2.line > e1.line || (e2.line == e1.line && e2.col > e1.col) then e2
      else if e1.line > e2.line || (e1.line == e2.line && e1.col > e2.col) then e1
      else e2
    if e1.line == e2.line && e1.col == e2.col then
      val left = stripExpected(e1.message)
      val right = stripExpected(e2.message)
      if left == right then further
      else further.copy(message = s"expected one of: $left | $right")
    else further

  def end: Parse[Unit] =
    from(_.expectEnd())

  /** Parse or throw with a short label (handy in worksheets). */
  def unsafe[A](using p: Parse[A])(input: String): A =
    p.parse(input).fold(e => throw IllegalArgumentException(e.toString), identity)

  private val NumRegex = """-?\d+""".r

  def extract[A](regex: Regex)(using p: Parse[A]): Parse[List[A]] =
    from: c =>
      val start = c.absolutePos
      val text = c.rest
      val ranges = regex.findAllMatchIn(text).map(m => (start + m.start, start + m.end)).toList
      collectWindows(c.origin, ranges, p, i => s"extract[$i]") match
        case Right(xs) =>
          c.advanceToEnd()
          Right(xs)
        case Left(e) =>
          c.restore(start)
          Left(e)

  def ints: Parse[List[Int]] = extract[Int](NumRegex)

  def longs: Parse[List[Long]] = extract[Long](NumRegex)
