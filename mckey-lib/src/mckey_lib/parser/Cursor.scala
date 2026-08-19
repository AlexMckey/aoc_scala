package mckey_lib.parser

/** Mutable view into remaining input for sequential [[Parse]] parsing.
  *
  * Holds an absolute `[pos, lim)` window into a newline-normalized origin so
  * sub-parses keep real line/column positions without copying the source.
  */
final class Cursor private[parser] (val origin: String, private var pos: Int, private val lim: Int):
  def limit: Int = lim

  def remaining: Int = (lim - pos).max(0)

  def isEmpty: Boolean = pos >= lim

  def absolutePos: Int = pos

  def lineCol: (Int, Int) = Cursor.lineColAt(origin, pos)

  def error(message: String): ParseError =
    val (line, col) = lineCol
    ParseError.at(line, col, message, currentLine)

  def currentLine: String =
    var lo = pos
    while lo > 0 && origin.charAt(lo - 1) != '\n' do lo -= 1
    var hi = pos
    while hi < origin.length && origin.charAt(hi) != '\n' do hi += 1
    origin.substring(lo, hi)

  def rest: String = origin.substring(pos, lim)

  def peek(n: Int): String =
    origin.substring(pos, (pos + n.max(0)).min(lim))

  def charAt(rel: Int): Char = origin.charAt(pos + rel)

  def sliceString(relFrom: Int, relTo: Int): String =
    origin.substring(pos + relFrom, pos + relTo)

  def startsWith(lit: String): Boolean =
    val n = lit.length
    pos + n <= lim && origin.startsWith(lit, pos)

  def skipWs(): Unit =
    while pos < lim && origin.charAt(pos).isWhitespace do pos += 1

  def skipHSpace(): Unit =
    while pos < lim && (origin.charAt(pos) == ' ' || origin.charAt(pos) == '\t') do pos += 1

  def expectLiteral(lit: String): Either[ParseError, Unit] =
    if startsWith(lit) then
      pos += lit.length
      Right(())
    else
      Left(error(s"expected literal ${Cursor.preview(lit)}, got ${Cursor.preview(peek(lit.length.max(8)))}"))

  /** Word at the current character — no skip. */
  def takeWordHere(): Either[ParseError, String] =
    if isEmpty || origin.charAt(pos).isWhitespace then Left(error("expected word"))
    else
      val start = pos
      while pos < lim && !origin.charAt(pos).isWhitespace do pos += 1
      Right(origin.substring(start, pos))

  def takeWord(): Either[ParseError, String] =
    val mark = pos
    skipHSpace()
    takeWordHere() match
      case Right(w) => Right(w)
      case Left(e) =>
        restore(mark)
        Left(e)

  def takeLine(): Either[ParseError, String] =
    if isEmpty then Right("")
    else
      val start = pos
      val nl = origin.indexOf('\n', pos)
      if nl < 0 || nl >= lim then
        pos = lim
        Right(origin.substring(start, lim))
      else
        pos = nl + 1
        Right(origin.substring(start, nl))

  def takeRest(): String =
    val r = rest
    pos = lim
    r

  def fork: Cursor = new Cursor(origin, pos, lim)

  def window(from: Int, until: Int): Cursor =
    val lo = from.max(0).min(lim)
    val hi = until.max(lo).min(lim)
    new Cursor(origin, lo, hi)

  def advance(n: Int): Unit =
    require(n >= 0, "advance by negative")
    pos = (pos + n).min(lim)

  def advanceToEnd(): Unit = pos = lim

  def restore(saved: Int): Unit =
    require(saved >= 0 && saved <= lim, "restore out of window")
    pos = saved

  def takeUntilLiteral(pat: String): Either[ParseError, String] =
    takeUntilWindow(pat).map(_.rest)

  def takeUntilWindow(pat: String): Either[ParseError, Cursor] =
    if pat.isEmpty then
      val sub = new Cursor(origin, pos, lim)
      pos = lim
      Right(sub)
    else
      val i = indexOfInWindow(pat)
      if i < 0 then
        Left(error(s"expected to find ${Cursor.preview(pat)} in ${Cursor.preview(peek(40), 40)}"))
      else
        val sub = new Cursor(origin, pos, i)
        pos = i + pat.length
        Right(sub)

  def expectEnd(): Either[ParseError, Unit] =
    skipWs()
    if !isEmpty then Left(error(s"unexpected trailing input: ${Cursor.preview(peek(40), 40)}"))
    else Right(())

  private def indexOfInWindow(pat: String): Int =
    val i = origin.indexOf(pat, pos)
    if i >= 0 && i + pat.length <= lim then i else -1

object Cursor:
  def apply(input: String): Cursor =
    val normalized = normalizeNewlines(input)
    new Cursor(normalized, 0, normalized.length)

  /** Single CRLF/CR → LF conversion used by every parse path. */
  def normalizeNewlines(s: String): String =
    if s.indexOf('\r') < 0 then s
    else s.replace("\r\n", "\n").replace('\r', '\n')

  def preview(s: String, max: Int = 16): String =
    val shown = s.take(max)
    val suffix = if s.length > max then "…" else ""
    s"\"$shown$suffix\""

  def lineColAt(s: String, index: Int): (Int, Int) =
    val byte = index.min(s.length).max(0)
    var line = 1
    var col = 1
    var i = 0
    while i < byte do
      if s.charAt(i) == '\n' then
        line += 1
        col = 1
      else col += 1
      i += 1
    (line, col)
