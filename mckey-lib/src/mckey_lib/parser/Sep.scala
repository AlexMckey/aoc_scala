package mckey_lib.parser

/** How a collection window is split.
  *
  * Closed language used by `{field:spec}`, `.sepBy(spec)`, and the Layer-1 ladder.
  * Named specs drop empty chunks. Quoted / other literals are exact and keep empties.
  */
enum Sep:
  /** Exact string. Empty chunks are kept unless `dropEmpty` is true.
    * `padHws` trims one run of spaces/tabs from each chunk edge, including the
    * outer edges of the whole collection (Layer-1 / `:comma`).
    */
  case Exact(value: String, dropEmpty: Boolean = false, padHws: Boolean = false)
  /** A run of horizontal whitespace (space / tab). Empty chunks are dropped. */
  case Hws
  /** One newline. Interior empty lines are kept unless `dropEmpty`. */
  case Newline(dropEmpty: Boolean)
  /** Blank line: a run of two or more LFs (like [[Hws]] is a run of spaces).
    * Extra LFs are part of the separator, so `dropEmpty = false` does not invent
    * interior empty blocks between them. Keep empty blocks with exact `"\n\n"`.
    */
  case Blank(dropEmpty: Boolean)
  /** No split: repeat the element parser. Newlines between items are skipped. */
  case Glued

  def dropsEmpty: Boolean = this match
    case Exact(_, drop, _) => drop
    case Hws               => true
    case Newline(drop)     => drop
    case Blank(drop)       => drop
    case Glued             => false

  /** Named specs ignore `dropEmpty`: [[Sep.Hws]] always drops empty chunks, [[Sep.Glued]]
    * has no chunks to drop.
    */
  def withDropEmpty(drop: Boolean): Sep = this match
    case Exact(value, _, pad) => Exact(value, drop, pad)
    case Newline(_)           => Newline(drop)
    case Blank(_)             => Blank(drop)
    case other                => other

  /** Canonical string used in errors and `chooseSeparator`.
    * Keep-empty newline/blank forms use the raw control characters (`"\n"`,
    * `"\n\n"`), matching the exact-separator spelling.
    */
  def key: String = this match
    case Exact(value, _, _) => value
    case Hws                => "hws"
    case Newline(true)      => "line"
    case Newline(false)     => "\n"
    case Blank(true)        => "blocks"
    case Blank(false)       => "\n\n"
    case Glued              => "glued"

object Sep:
  /** Named spec `:comma` — comma-separated chunks with optional spaces/tabs around
    * every chunk, including the start and end of the collection.
    */
  val comma: Sep = Exact(",", padHws = true)

  /** Named spec `:line` — newline, empty lines dropped. */
  val line: Sep = Newline(true)

  /** Named spec `:blocks` — blank line, empty blocks dropped. */
  val blocks: Sep = Blank(true)

  val Ladder: List[Sep] = List(Blank(true), Newline(true), comma, Hws)

  def parseSpec(raw: String): Either[String, Sep] =
    if raw.isEmpty then
      Left("empty separator after ':' (use :glued, :hws, :line, :blocks, :comma, or a literal)")
    else if raw.charAt(0) == '\'' then quotedExact(raw, '\'')
    else if raw.charAt(0) == '"' then quotedExact(raw, '"')
    else parseBare(raw)

  private def quotedExact(raw: String, q: Char): Either[String, Sep] =
    readQuoted(raw, q).flatMap: s =>
      if s.isEmpty then Left("empty quoted separator (use :glued)")
      else Right(Exact(s))

  private def parseBare(raw: String): Either[String, Sep] = raw match
    case "hws"                                         => Right(Hws)
    case "line"                                        => Right(Newline(true))
    case "blocks"                                      => Right(Blank(true))
    case "glued"                                       => Right(Glued)
    case "comma"                                       => Right(comma)
    case "ws" | "nl" | "lines" | "blank"               =>
      Left(
        s"'$raw' is not a separator spec; use :hws, :line, :blocks, :glued, :comma, or a quoted/exact literal"
      )
    case other                                         => Right(Exact(other))

  /** Strongest ladder separator present in an already LF-normalized core fragment. */
  private[parser] def choose(core: String): Sep =
    choose(core, 0, core.length)

  private[parser] def choose(origin: String, from: Int, until: Int): Sep =
    if containsAt(origin, from, until, '\n', '\n') then Blank(true)
    else if containsChar(origin, from, until, '\n') then Newline(true)
    else if containsChar(origin, from, until, ',') then Exact(",", padHws = true)
    else if existsHSpace(origin, from, until) then Hws
    else Glued

  private def containsChar(origin: String, from: Int, until: Int, ch: Char): Boolean =
    val i = origin.indexOf(ch, from)
    i >= 0 && i < until

  private def containsAt(origin: String, from: Int, until: Int, a: Char, b: Char): Boolean =
    var i = from
    while i + 1 < until do
      if origin.charAt(i) == a && origin.charAt(i + 1) == b then return true
      i += 1
    false

  private def existsHSpace(origin: String, from: Int, until: Int): Boolean =
    var i = from
    while i < until do
      if isHSpace(origin.charAt(i)) then return true
      i += 1
    false

  private[parser] def stripTrailingLFs(origin: String, from: Int, until: Int): Int =
    var end = until
    while end > from && origin.charAt(end - 1) == '\n' do end -= 1
    end

  private[parser] def stripTrailingLFs(s: String): String =
    val end = stripTrailingLFs(s, 0, s.length)
    if end == s.length then s else s.substring(0, end)

  /** Half-open `[from, until)` ranges. `origin` must already be LF-normalized. */
  private[parser] def splitRanges(origin: String, from: Int, until: Int, sep: Sep): List[(Int, Int)] =
    sep match
      case Glued =>
        if until > from then List((from, until)) else Nil
      case Hws =>
        splitHws(origin, from, until)
      case Newline(dropEmpty) =>
        splitNewline(origin, from, until, dropEmpty)
      case Blank(dropEmpty) =>
        splitBlank(origin, from, until, dropEmpty)
      case Exact(value, dropEmpty, padHws) =>
        splitExact(origin, from, until, value, dropEmpty, padHws)

  private def isHSpace(ch: Char): Boolean = ch == ' ' || ch == '\t'

  private def splitHws(origin: String, from: Int, until: Int): List[(Int, Int)] =
    val out = List.newBuilder[(Int, Int)]
    var i = from
    while i < until do
      while i < until && isHSpace(origin.charAt(i)) do i += 1
      if i < until then
        val start = i
        while i < until && !isHSpace(origin.charAt(i)) do i += 1
        out += ((start, i))
    out.result()

  private def splitNewline(origin: String, from: Int, until: Int, dropEmpty: Boolean): List[(Int, Int)] =
    val out = List.newBuilder[(Int, Int)]
    var i = from
    while i <= until do
      val nl = origin.indexOf('\n', i)
      val end = if nl < 0 || nl >= until then until else nl
      if !dropEmpty || end > i then out += ((i, end))
      if nl < 0 || nl >= until then i = until + 1
      else i = nl + 1
    out.result()

  private def splitBlank(origin: String, from: Int, until: Int, dropEmpty: Boolean): List[(Int, Int)] =
    val out = List.newBuilder[(Int, Int)]
    var i = from
    while i <= until do
      val blank = indexOfBlankLine(origin, i, until)
      val end = if blank < 0 then until else blank
      if !dropEmpty || end > i then out += ((i, end))
      if blank < 0 then i = until + 1
      else
        var j = blank
        while j < until && origin.charAt(j) == '\n' do j += 1
        i = j
    out.result()

  private def splitExact(
      origin: String,
      from: Int,
      until: Int,
      value: String,
      dropEmpty: Boolean,
      padHws: Boolean
  ): List[(Int, Int)] =
    val out = List.newBuilder[(Int, Int)]
    val n = value.length
    if n == 0 then
      // Defensive: sepBy rejects Exact(""). Keep splitRanges total on one fragment.
      val (lo, hi) = trimHws(origin, from, until, padHws)
      if !dropEmpty || hi > lo then out += ((lo, hi))
    else
      var i = from
      while i <= until do
        val found = origin.indexOf(value, i)
        val inWindow = found >= 0 && found + n <= until
        val end = if inWindow then found else until
        val (lo, hi) = trimHws(origin, i, end, padHws)
        if !dropEmpty || hi > lo then out += ((lo, hi))
        if !inWindow then i = until + 1
        else i = found + n
    out.result()

  private def trimHws(origin: String, from: Int, until: Int, pad: Boolean): (Int, Int) =
    if !pad then (from, until)
    else
      var lo = from
      var hi = until
      while lo < hi && isHSpace(origin.charAt(lo)) do lo += 1
      while hi > lo && isHSpace(origin.charAt(hi - 1)) do hi -= 1
      (lo, hi)

  private def indexOfBlankLine(s: String, from: Int, until: Int): Int =
    var i = from
    while i + 1 < until do
      if s.charAt(i) == '\n' && s.charAt(i + 1) == '\n' then return i
      i += 1
    -1

  private def readQuoted(raw: String, q: Char): Either[String, String] =
    if raw.length < 2 || raw.charAt(0) != q then Left(s"expected $q-quoted separator")
    else
      val sb = StringBuilder()
      var i = 1
      var closed = false
      while i < raw.length && !closed do
        raw.charAt(i) match
          case c if c == q =>
            closed = true
            i += 1
          case '\\' if i + 1 < raw.length =>
            raw.charAt(i + 1) match
              case 'n'  => sb.append('\n'); i += 2
              case 't'  => sb.append('\t'); i += 2
              case 'r'  =>
                return Left(
                  "\\r separator is unavailable because input newlines are normalized to \\n"
                )
              case '\\' => sb.append('\\'); i += 2
              case c if c == q =>
                sb.append(c)
                i += 2
              case c =>
                return Left(s"unknown escape '\\$c' in quoted separator (use \\n, \\t, \\\\ )")
          case c =>
            sb.append(c)
            i += 1
      if !closed then Left(s"unclosed $q-quoted separator")
      else if i != raw.length then Left(s"trailing junk after separator: '${raw.substring(i)}'")
      else Right(sb.toString)
