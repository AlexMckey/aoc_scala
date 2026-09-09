package mckey_lib.parser

import scala.annotation.targetName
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
  * | **3** | combinators on [[Parse]] | `sepBy`, `lines`, `blocks`, `many`, `.opt`, `.attempt` |
  * | **4** | domain givens next to the type | `Dir`, `Pos`, `Grid[Char]` |
  */
trait Parse[A]:
  self =>
  def parseFrom(c: Cursor): Either[ParseError, A]

  /** Parse a complete fragment. Trailing newlines are allowed; other leftover is an error. */
  def parse(input: String): Parsed[A] =
    val c = Cursor(input)
    for
      v <- parseFrom(c)
      _ <- c.expectEnd()
    yield v

  /** Parse a complete fragment of newline-normalized input.
    *
    * Nothing may remain in the cursor window after the parser runs. Combinators
    * that already consumed trailing LFs as terminators still succeed. This is
    * not a byte-for-byte check of the original string.
    */
  def parseExact(input: String): Parsed[A] =
    val c = Cursor(input)
    for
      v <- parseFrom(c)
      _ <- c.expectEndExact()
    yield v

  def map[B](f: A => B): Parse[B] =
    c => self.parseFrom(c).map(f)

  /** Convert a successful value. A detached [[ParseError]] is attached to the
    * start of this token; an already positioned error is kept as-is.
    */
  def emap[B](f: A => Either[ParseError, B]): Parse[B] =
    c =>
      val mark = c.absolutePos
      self.parseFrom(c).flatMap: value =>
        f(value).left.map(_.positionedIfDetached(c.origin, mark))

  /** Convert a successful value. Failure is attached to the start of this token. */
  def validate[B](f: A => Either[String, B]): Parse[B] =
    c =>
      val mark = c.absolutePos
      self.parseFrom(c).flatMap: value =>
        f(value).left.map(message => c.errorAt(mark, message))

  /** Sequential continuation. Does not restore this parser if the continuation fails. */
  def flatMap[B](f: A => Parse[B]): Parse[B] =
    c => self.parseFrom(c).flatMap(a => f(a).parseFrom(c))

  def zip[B](pb: Parse[B]): Parse[(A, B)] =
    for
      a <- self
      b <- pb
    yield (a, b)

  /** Run `pb` after this parser and keep `pb`'s value. */
  def thenKeep[B](pb: Parse[B]): Parse[B] =
    flatMap(_ => pb)

  /** Run `pb` after this parser and keep this parser's value. */
  def keepThen[B](pb: Parse[B]): Parse[A] =
    for
      a <- self
      _ <- pb
    yield a

  def between[O, C](open: Parse[O], close: Parse[C]): Parse[A] =
    open.thenKeep(self).keepThen(close)

  /** Prefer this parser; if it is an empty failure, try `other`. */
  def |(other: Parse[A]): Parse[A] =
    Parse.either(self, other)

  def sepBy(sep: Sep): Parse[List[A]] =
    Parse.sepBy(self, sep)

  def sepBy(spec: String): Parse[List[A]] =
    Parse.sepBy(self, spec)

  def sepBy(spec: String, dropEmpty: Boolean): Parse[List[A]] =
    Parse.sepBy(self, spec, dropEmpty)

  def sepBy1(sep: Sep): Parse[List[A]] =
    Parse.sepBy1(self, sep)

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

  /** Horizontal-whitespace separated list (`Sep.Hws`). Not [[Word]]. */
  def words: Parse[List[A]] =
    Parse.words(self)

  /** Comma-separated list with optional spaces/tabs around chunks (`Sep.comma`). */
  def csv: Parse[List[A]] =
    Parse.csv(self)

  def glued: Parse[List[A]] =
    Parse.glued(self)

  /** On failure, restore the cursor and report an empty failure. */
  def attempt: Parse[A] =
    Parse.attempt(self)

  /** On failure, report a committed failure (`|` / `.opt` will not retry). */
  def cut: Parse[A] =
    Parse.cut(self)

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

  /** Optional `+`/`-`, then digits. `+123` is accepted (`String.toIntOption`). */
  private def parseSignedIntegral[A](
      c: Cursor,
      label: String,
      convert: String => Option[A]
  ): Either[ParseError, A] =
    if c.isEmpty then
      Left(c.error(s"expected $label"))
    else
      var end = 0
      val first = c.charAt(0)
      if first == '+' || first == '-' then end = 1
      val startDigits = end
      while end < c.remaining && isAsciiDigit(c.charAt(end)) do end += 1
      if end == startDigits then
        Left(c.error(s"expected $label, got ${Cursor.preview(c.peek(8), 8)}"))
      else
        val token = c.sliceString(0, end)
        convert(token) match
          case Some(v) =>
            c.advance(end)
            Right(v)
          case None =>
            val err = c.error(s"invalid $label: $token").asCommitted
            c.advance(end)
            Left(err)

  /** Sign, digits, optional fraction, optional exponent. Stops before the next delimiter.
    * An incomplete exponent (`1e`, `1e+`) is not part of the token — the mantissa is kept.
    */
  private def parseDoubleToken(c: Cursor): Either[ParseError, Double] =
    if c.isEmpty then
      Left(c.error("expected Double"))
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
        Left(c.error(s"expected Double, got ${Cursor.preview(c.peek(8), 8)}"))
      else
        if end < c.remaining && (c.charAt(end) == 'e' || c.charAt(end) == 'E') then
          val expMark = end
          end += 1
          if end < c.remaining && (c.charAt(end) == '+' || c.charAt(end) == '-') then end += 1
          val expDigits = end
          while end < c.remaining && isAsciiDigit(c.charAt(end)) do end += 1
          if end == expDigits then end = expMark // "1e" / "1e+" → mantissa only
        val token = c.sliceString(0, end)
        token.toDoubleOption match
          case Some(v) =>
            c.advance(end)
            Right(v)
          case None =>
            val err = c.error(s"invalid Double: $token").asCommitted
            c.advance(end)
            Left(err)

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
      if c.isEmpty then Left(c.error("expected char"))
      else
        val ch = c.charAt(0)
        c.advance(1)
        Right(ch)

  given Parse[Boolean] with
    def parseFrom(c: Cursor): Either[ParseError, Boolean] =
      val mark = c.absolutePos
      c.takeWordHere() match
        case Left(e) => Left(e)
        case Right(token) =>
          token.toLowerCase match
            case "true"  => Right(true)
            case "false" => Right(false)
            case _ =>
              Left(c.errorAt(mark, s"expected bool, got ${Cursor.preview(token)}").asCommitted)

  // ---------------------------------------------------------------------------
  // Layer 1 — separator ladder + collection / product givens
  // ---------------------------------------------------------------------------

  /** Strongest-to-weakest separators for type-driven `List[A]` parsing. */
  val SeparatorLadder: List[String] = Sep.Ladder.map(_.key)

  /** Debug helper: the Layer-1 ladder key for `input`. Prefer [[explainSeparator]]. */
  def chooseSeparator(s: String): String =
    val core = Sep.stripTrailingLFs(Cursor.normalizeNewlines(s))
    Sep.choose(core).key

  /** Debug helper: which ladder separator Layer 1 would pick, and why. */
  def explainSeparator(input: String): String =
    val core = Sep.stripTrailingLFs(Cursor.normalizeNewlines(input))
    val selected = Sep.choose(core)
    val present = Sep.Ladder.filter:
      case Sep.Hws            => core.exists(ch => ch == ' ' || ch == '\t')
      case Sep.Newline(_)     => core.contains("\n")
      case Sep.Blank(_)       => core.contains("\n\n")
      case Sep.Exact(v, _, _) => core.contains(v)
      case Sep.Glued          => false
    val shown = present.map(s => Cursor.preview(s.key))
    s"selected separator: ${Cursor.preview(selected.key)}\ncandidates found: [${shown.mkString(", ")}]"

  private def ladderHint(sep: Sep): String =
    s"separator ${Cursor.preview(sep.key)} was selected by Layer 1; consider List[List[_]] / List[(_, _)] or explicit .sepBy(...)"

  private def parseWindow[A](origin: String, lo: Int, hi: Int, p: Parse[A]): Either[ParseError, A] =
    val sub = new Cursor(origin, lo, hi)
    for
      v <- p.parseFrom(sub)
      _ <- sub.expectEndExact()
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
        val sep = Sep.choose(c.origin, start, coreEnd)
        val parsed = sep match
          case Sep.Glued =>
            val sub = new Cursor(c.origin, start, coreEnd)
            glued(p).parseFrom(sub) match
              case Left(e) =>
                Left(if e.committed || sub.absolutePos > start then e.asCommitted else e)
              case Right(xs) =>
                sub.expectEndExact() match
                  case Left(e)  => Left(e.asCommitted)
                  case Right(_) => Right(xs)
          case _ =>
            val ranges = Sep.splitRanges(c.origin, start, coreEnd, sep)
            collectWindows(c.origin, ranges, p, i => s"[$i]").left.map(_.asCommitted)
        parsed match
          case Right(xs) =>
            c.advanceToEnd()
            Right(xs)
          case Left(e) =>
            Left(e.withMessage(s"${e.message}; ${ladderHint(sep)}"))

  given [A](using p: Parse[A]): Parse[List[A]] = listFromLadder

  given [A](using p: Parse[A]): Parse[Vector[A]] =
    summon[Parse[List[A]]].map(_.toVector)

  given [A](using p: Parse[A], ct: ClassTag[A]): Parse[Array[A]] =
    summon[Parse[List[A]]].map(_.toArray)

  /** `List[A]` then `.toSet` — duplicate elements are dropped, not rejected.
    * Prefer `List[A]` at the parse boundary and call `.toSet` in the day when
    * uniqueness is part of the model (2024/05 rules).
    */
  given [A](using p: Parse[A]): Parse[Set[A]] =
    summon[Parse[List[A]]].map(_.toSet)

  private def expectHSpace(c: Cursor): Either[ParseError, Unit] =
    val before = c.absolutePos
    c.skipHSpace()
    if c.absolutePos == before then Left(c.error("expected horizontal whitespace"))
    else Right(())

  given [A, B](using pa: Parse[A], pb: Parse[B]): Parse[(A, B)] with
    def parseFrom(c: Cursor): Either[ParseError, (A, B)] =
      for
        a <- pa.parseFrom(c)
        _ <- expectHSpace(c)
        b <- pb.parseFrom(c)
      yield (a, b)

  given [A, B, C](using pa: Parse[A], pb: Parse[B], pc: Parse[C]): Parse[(A, B, C)] with
    def parseFrom(c: Cursor): Either[ParseError, (A, B, C)] =
      for
        a  <- pa.parseFrom(c)
        _  <- expectHSpace(c)
        b  <- pb.parseFrom(c)
        _  <- expectHSpace(c)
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
        _  <- expectHSpace(c)
        b  <- pb.parseFrom(c)
        _  <- expectHSpace(c)
        c0 <- pc.parseFrom(c)
        _  <- expectHSpace(c)
        d  <- pd.parseFrom(c)
      yield (a, b, c0, d)

  // ---------------------------------------------------------------------------
  // Layer 2 — derivation entry
  // ---------------------------------------------------------------------------

  inline def derived[A]: Parse[A] = ${ ParseDerive.derivedImpl[A] }

  // ---------------------------------------------------------------------------
  // Layer 3 — combinators
  // ---------------------------------------------------------------------------

  def field[A](name: String, p: Parse[A]): Parse[A] =
    c => p.parseFrom(c).left.map(_.inField(name))

  /** Optional horizontal whitespace (template `~`). */
  def softWs: Parse[Unit] =
    from: c =>
      c.skipHSpace()
      Right(())

  /** Exact template literal, including any whitespace as written. */
  def lit(s: String): Parse[Unit] =
    from: c =>
      if s.isEmpty then Right(())
      else c.expectLiteral(s)

  def zip[A, B](pa: Parse[A], pb: Parse[B]): Parse[(A, B)] =
    pa.zip(pb)

  def thenKeep[A, B](pa: Parse[A], pb: Parse[B]): Parse[B] =
    pa.thenKeep(pb)

  def keepThen[A, B](pa: Parse[A], pb: Parse[B]): Parse[A] =
    pa.keepThen(pb)

  def between[A, O, C](p: Parse[A], open: Parse[O], close: Parse[C]): Parse[A] =
    p.between(open, close)

  /** Parse `A` in the fragment before `stop`. The stop literal is consumed even
    * if the fragment parser fails, so a later `|` alternative is not tried.
    */
  def valueUntil[A](stop: String)(using p: Parse[A]): Parse[A] =
    from: c =>
      c.takeUntilWindow(stop) match
        case Left(e) => Left(e)
        case Right(frag) =>
          val parsed =
            for
              v <- p.parseFrom(frag)
              _ <- frag.expectEndExact()
            yield v
          parsed.left.map(_.asCommitted)

  /** Like [[valueUntil]], then split the fragment with `spec`. The stop literal
    * is consumed even if the collection parser fails.
    */
  def sepUntil[A](spec: String, stop: String)(using p: Parse[A]): Parse[List[A]] =
    from: c =>
      c.takeUntilWindow(stop) match
        case Left(e) => Left(e)
        case Right(frag) =>
          val parsed =
            for
              xs <- Parse.sepBy(p, spec).parseFrom(frag)
              _  <- frag.expectEndExact()
            yield xs
          parsed.left.map(_.asCommitted)

  def sepBy[A](p: Parse[A], spec: String): Parse[List[A]] =
    Sep.parseSpec(spec) match
      case Right(sep) => sepBy(p, sep)
      case Left(msg)  => specError(msg)

  def sepBy[A](p: Parse[A], spec: String, dropEmpty: Boolean): Parse[List[A]] =
    Sep.parseSpec(spec) match
      case Right(sep) => sepBySep(p, sep.withDropEmpty(dropEmpty))
      case Left(msg)  => specError(msg)

  def sepBy[A](p: Parse[A], sep: Sep): Parse[List[A]] =
    sep match
      case Sep.Exact("", _, _) => specError("empty separator (use Sep.Glued)")
      case _                   => sepBySep(p, sep)

  def sepBy1[A](p: Parse[A], spec: String): Parse[List[A]] =
    Sep.parseSpec(spec) match
      case Right(sep) => sepBy1(p, sep)
      case Left(msg)  => specError(msg)

  def sepBy1[A](p: Parse[A], spec: String, dropEmpty: Boolean): Parse[List[A]] =
    Sep.parseSpec(spec) match
      case Right(sep) => sepBy1Sep(p, sep.withDropEmpty(dropEmpty))
      case Left(msg)  => specError(msg)

  def sepBy1[A](p: Parse[A], sep: Sep): Parse[List[A]] =
    sep match
      case Sep.Exact("", _, _) => specError("empty separator (use Sep.Glued)")
      case _                   => sepBy1Sep(p, sep)

  private def specError[A](msg: String): Parse[A] =
    from(c => Left(c.error(msg)))

  private def sepBy1Sep[A](p: Parse[A], sep: Sep): Parse[List[A]] =
    from: c =>
      val mark = c.absolutePos
      sepBySep(p, sep).parseFrom(c).flatMap:
        case Nil =>
          c.restore(mark)
          Left(c.error("expected at least one element"))
        case xs => Right(xs)

  private def sepBySep[A](p: Parse[A], sep: Sep): Parse[List[A]] =
    sep match
      case Sep.Glued => glued(p)
      case _ =>
        from: c =>
          splitAndCollect(c, sep, i => s"[$i]")(using p)

  /** Repeat `p` with no separator. Newlines between items are skipped (wrapped paths).
    * A window of only newlines is `Nil`, not an error.
    */
  def glued[A](p: Parse[A]): Parse[List[A]] =
    from: c =>
      val out = List.newBuilder[A]
      var i = 0
      var continue = true
      var err: Option[ParseError] = None
      while continue && !c.isEmpty do
        val beforeSkip = c.absolutePos
        c.skipNewlines()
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
              val labeled = e.inField(s"[$i]")
              err = Some(
                if labeled.committed || c.absolutePos > beforeSkip then labeled.asCommitted
                else labeled
              )
              continue = false
      err match
        case Some(e) => Left(e)
        case None    => Right(out.result())

  /** Split the remaining window, parse each range, restore the outer cursor on failure. */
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
        val started = e.committed || ranges.exists((lo, hi) => hi > lo)
        Left(if started then e.asCommitted else e)

  @targetName("linesOf")
  def lines[A](p: Parse[A]): Parse[List[A]] =
    lines(using p)

  def lines[A](using p: Parse[A]): Parse[List[A]] =
    from(c => splitAndCollect(c, Sep.Newline(dropEmpty = true), i => s"line[$i]"))

  def lines1[A](using p: Parse[A]): Parse[List[A]] =
    from: c =>
      val mark = c.absolutePos
      lines.parseFrom(c).flatMap:
        case Nil =>
          c.restore(mark)
          Left(c.error("expected at least one line"))
        case xs => Right(xs)

  def blocks[A](using p: Parse[A]): Parse[List[A]] =
    from(c => splitAndCollect(c, Sep.Blank(dropEmpty = true), i => s"block[$i]"))

  def blocks1[A](using p: Parse[A]): Parse[List[A]] =
    from: c =>
      val mark = c.absolutePos
      blocks.parseFrom(c).flatMap:
        case Nil =>
          c.restore(mark)
          Left(c.error("expected at least one block"))
        case xs => Right(xs)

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
            if c.absolutePos == mark && !e.committed then continue = false
            else
              err = Some(e.asCommitted)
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
        case Right(v) => Right(Some(v))
        case Left(e) if isEmptyFailure(c, mark, e) => Right(None)
        case Left(e) => Left(e)

  /** Prefer `left`; if it is an empty failure, try `right`. */
  def either[A](left: Parse[A], right: Parse[A]): Parse[A] =
    from: c =>
      val mark = c.absolutePos
      left.parseFrom(c) match
        case Right(v) => Right(v)
        case Left(e1) =>
          if !isEmptyFailure(c, mark, e1) then Left(e1)
          else
            right.parseFrom(c) match
              case Right(v)  => Right(v)
              case Left(e2) => Left(mergeErrors(e1, e2))

  /** Restore the cursor and report any failure as empty. */
  def attempt[A](p: Parse[A]): Parse[A] =
    from: c =>
      val mark = c.absolutePos
      p.parseFrom(c) match
        case Right(v) => Right(v)
        case Left(e) =>
          c.restore(mark)
          Left(e.asEmpty)

  /** Report any failure as committed. */
  def cut[A](p: Parse[A]): Parse[A] =
    from(c => p.parseFrom(c).left.map(_.asCommitted))

  /** Horizontal-whitespace separated list. Not [[Word]]. */
  def words[A](p: Parse[A]): Parse[List[A]] =
    p.sepBy(Sep.Hws)

  /** Comma-separated list with optional spaces/tabs around every chunk. */
  def csv[A](p: Parse[A]): Parse[List[A]] =
    p.sepBy(Sep.comma)

  /** Leaf aliases for Layer-3 composition (`Parse.int.words.lines`). */
  def int: Parse[Int] = summon
  def long: Parse[Long] = summon

  private def isEmptyFailure(c: Cursor, mark: Int, e: ParseError): Boolean =
    !e.committed && c.absolutePos == mark

  private def expectationBody(message: String): Option[String] =
    val oneOf = "expected one of: "
    val expected = "expected "
    if message.startsWith(oneOf) then Some(message.substring(oneOf.length))
    else if message.startsWith(expected) then Some(message.substring(expected.length))
    else None

  private def splitExpectationValues(body: String): List[String] =
    body.split("\\s*\\|\\s*").toList.map(_.trim).filter(_.nonEmpty)

  private def renderExpected(values: List[String]): String =
    values.distinct match
      case Nil          => "expected value"
      case List(single) => s"expected $single"
      case many         => s"expected one of: ${many.mkString(" | ")}"

  private def preferredBase(e1: ParseError, e2: ParseError): ParseError =
    (e1.source, e2.source) match
      case (Some(_), None) => e1
      case (None, Some(_)) => e2
      case _               => e1

  private def chooseMoreSpecific(e1: ParseError, e2: ParseError): ParseError =
    val base = preferredBase(e1, e2)
    (expectationBody(e1.message), expectationBody(e2.message)) match
      case (Some(_), None) => base.withMessage(e2.message)
      case (None, Some(_)) => base.withMessage(e1.message)
      case _               => base

  private[parser] def betterError(
      current: ParseError | Null,
      next: ParseError
  ): ParseError =
    if current == null then next
    else mergeErrors(current.nn, next)

  private[parser] def mergeErrors(e1: ParseError, e2: ParseError): ParseError =
    if e1.offset > e2.offset then e1
    else if e2.offset > e1.offset then e2
    else mergeExpectedAtSameOffset(e1, e2)

  private def mergeExpectedAtSameOffset(e1: ParseError, e2: ParseError): ParseError =
    val mergedPath = if e1.path == e2.path then e1.path else ""
    val base = preferredBase(e1, e2)
    (expectationBody(e1.message), expectationBody(e2.message)) match
      case (Some(left), Some(right)) =>
        val values = splitExpectationValues(left) ++ splitExpectationValues(right)
        base.withMessage(renderExpected(values)).withPath(mergedPath)
      case _ =>
        chooseMoreSpecific(e1, e2).withPath(mergedPath)

  /** Succeed if only trailing newlines remain (same rule as [[Parse.parse]]). */
  def end: Parse[Unit] =
    from(_.expectEnd())

  /** Parse or throw with a short label (handy in worksheets). */
  def unsafe[A](using p: Parse[A])(input: String): A =
    p.parse(input).fold(e => throw IllegalArgumentException(e.toString), identity)

  private val NumRegex = """-?\d+""".r

  /** One token at the current position (`Matcher.region` + `lookingAt`).
    * Does not search the remainder — that is [[extract]]. Empty matches are
    * rejected (empty failure). Not part of `@fmt`.
    */
  def regex(pattern: Regex, expected: String): Parse[String] =
    from: c =>
      val m = pattern.pattern.matcher(c.origin)
      m.region(c.absolutePos, c.limit)
      if !m.lookingAt() then Left(c.error(s"expected $expected"))
      else
        val n = m.end() - m.start()
        if n == 0 then Left(c.error(s"regex for $expected matched an empty string"))
        else
          val token = c.origin.substring(m.start(), m.end())
          c.advance(n)
          Right(token)

  /** Collect every non-overlapping match of `regex` in the remaining window and
    * parse each match as `A`. A zero-width match is an error — use a pattern
    * that always consumes characters (`\\d+`, not `\\d*`).
    */
  def extract[A](regex: Regex)(using p: Parse[A]): Parse[List[A]] =
    from: c =>
      val start = c.absolutePos
      val matcher = regex.pattern.matcher(c.origin)
      matcher.region(start, c.limit)
      val ranges = List.newBuilder[(Int, Int)]
      var zeroWidthAt = -1
      while matcher.find() && zeroWidthAt < 0 do
        if matcher.end() == matcher.start() then zeroWidthAt = matcher.start()
        else ranges += ((matcher.start(), matcher.end()))
      if zeroWidthAt >= 0 then
        Left(c.errorAt(zeroWidthAt, "extract regex matched an empty string"))
      else
        collectWindows(c.origin, ranges.result(), p, i => s"extract[$i]") match
          case Right(xs) =>
            c.advanceToEnd()
            Right(xs)
          case Left(e) =>
            c.restore(start)
            Left(e.asCommitted)

  def ints: Parse[List[Int]] = extract[Int](NumRegex)

  def longs: Parse[List[Long]] = extract[Long](NumRegex)
