package mckey_lib.parser

/** How a collection window is split.
  *
  * Closed language used by `{field:spec}`, `.sepBy(spec)`, and the Layer-1 ladder.
  * Exact literals are the default; a few names are synonyms.
  */
enum Sep:
  /** Exact string. Empty chunks are kept unless `dropEmpty` is true. */
  case Exact(value: String, dropEmpty: Boolean = false)
  /** Python `split()`: a run of any whitespace. Empty chunks are dropped. */
  case Ws
  /** One newline. Interior empty lines are kept unless `dropEmpty`. */
  case Newline(dropEmpty: Boolean)
  /** Blank line (`\n\n`); extra LFs are consumed. */
  case Blank(dropEmpty: Boolean)
  /** No split: repeat the element parser, skipping whitespace between items. */
  case Glued

  def dropsEmpty: Boolean = this match
    case Exact(_, drop) => drop
    case Ws             => true
    case Newline(drop)  => drop
    case Blank(drop)    => drop
    case Glued          => false

  def withDropEmpty(drop: Boolean): Sep = this match
    case Exact(value, _) => Exact(value, drop)
    case Newline(_)      => Newline(drop)
    case Blank(_)        => Blank(drop)
    case other           => other

  /** Canonical string used in errors and `chooseSeparator`. */
  def key: String = this match
    case Exact(value, _) => value
    case Ws              => " "
    case Newline(_)      => "\n"
    case Blank(_)        => "\n\n"
    case Glued           => "glued"

object Sep:
  val Ladder: List[Sep] = List(Blank(false), Newline(false), Exact(","), Ws)

  def parseSpec(raw: String): Either[String, Sep] =
    if raw.isEmpty then
      Left("empty separator after ':' (use :glued, :ws, :nl, :blank, or a literal)")
    else if raw.charAt(0) == '\'' then readQuoted(raw, '\'').map(Exact(_))
    else if raw.charAt(0) == '"' then readQuoted(raw, '"').map(Exact(_))
    else Right(parseBare(raw))

  def parseBare(raw: String): Sep = raw match
    case "ws"                                          => Ws
    case "nl" | "\n"                                   => Newline(false)
    case "lines"                                       => Newline(true)
    case "blank" | "\n\n"                              => Blank(false)
    case "blocks"                                      => Blank(true)
    case "glued"                                       => Glued
    case s if s.nonEmpty && s.forall(isHSpace)         => Ws
    case other                                         => Exact(other)

  /** Strongest ladder separator present in an already LF-normalized core fragment. */
  def choose(core: String): Sep =
    if core.contains("\n\n") then Blank(false)
    else if core.contains("\n") then Newline(false)
    else if core.contains(",") then Exact(",")
    else Ws

  def stripTrailingLFs(origin: String, from: Int, until: Int): Int =
    var end = until
    while end > from && origin.charAt(end - 1) == '\n' do end -= 1
    end

  def stripTrailingLFs(s: String): String =
    val end = stripTrailingLFs(s, 0, s.length)
    if end == s.length then s else s.substring(0, end)

  /** Half-open `[from, until)` ranges. `origin` must already be LF-normalized. */
  def splitRanges(origin: String, from: Int, until: Int, sep: Sep): List[(Int, Int)] =
    sep match
      case Glued =>
        if until > from then List((from, until)) else Nil
      case Ws =>
        splitWs(origin, from, until)
      case Newline(dropEmpty) =>
        splitNewline(origin, from, until, dropEmpty)
      case Blank(dropEmpty) =>
        splitBlank(origin, from, until, dropEmpty)
      case Exact(value, dropEmpty) =>
        splitExact(origin, from, until, value, dropEmpty)

  private def isHSpace(ch: Char): Boolean = ch == ' ' || ch == '\t'

  private def splitWs(origin: String, from: Int, until: Int): List[(Int, Int)] =
    val out = List.newBuilder[(Int, Int)]
    var i = from
    while i < until do
      while i < until && origin.charAt(i).isWhitespace do i += 1
      if i < until then
        val start = i
        while i < until && !origin.charAt(i).isWhitespace do i += 1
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
      dropEmpty: Boolean
  ): List[(Int, Int)] =
    val out = List.newBuilder[(Int, Int)]
    val n = value.length
    if n == 0 then
      if !dropEmpty || until > from then out += ((from, until))
    else
      var i = from
      while i <= until do
        val found = origin.indexOf(value, i)
        val inWindow = found >= 0 && found + n <= until
        val end = if inWindow then found else until
        if !dropEmpty || end > i then out += ((i, end))
        if !inWindow then i = until + 1
        else i = found + n
    out.result()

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
            sb.append(raw.charAt(i + 1))
            i += 2
          case c =>
            sb.append(c)
            i += 1
      if !closed then Left(s"unclosed $q-quoted separator")
      else if i != raw.length then Left(s"trailing junk after separator: '${raw.substring(i)}'")
      else Right(sb.toString)
