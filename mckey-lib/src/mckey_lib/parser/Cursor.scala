package mckey_lib.parser

/** Mutable view into remaining input for sequential [[Parse]] parsing.
  *
  * Zero-copy windows over normalized input: an absolute `[pos, lim)` range into
  * a newline-normalized origin, so sub-parses keep real line/column positions
  * without slicing the source. This is not allocation-free — normalization,
  * tokens, collections, and split bounds still allocate.
  */
final class Cursor private[parser] (
    val origin: String,
    private var pos: Int,
    private val lim: Int,
    private val base: Int
):
  private[parser] def this(origin: String, pos: Int, lim: Int) =
    this(origin, pos, lim, pos)

  require(base >= 0, "negative cursor base")
  require(base <= pos, "cursor position before base")
  require(pos <= lim, "cursor position after limit")
  require(lim <= origin.length, "cursor limit after source end")

  def limit: Int = lim

  def remaining: Int = (lim - pos).max(0)

  def isEmpty: Boolean = pos >= lim

  def absolutePos: Int = pos

  /** 1-based line and column. Scans from the start of `origin` (O(offset)). */
  def lineCol: (Int, Int) = Cursor.lineColAt(origin, pos)

  def error(message: String): ParseError =
    errorAt(pos, message)

  def errorAt(absPos: Int, message: String): ParseError =
    ParseError.at(origin, absPos.max(base).min(lim), message)

  def currentLine: String = ParseError.currentLineAt(origin, pos)

  def rest: String = origin.substring(pos, lim)

  /** Lookahead copy of up to `n` characters. Does not move the cursor. */
  def peek(n: Int): String =
    val count = n.max(0).min(remaining)
    origin.substring(pos, pos + count)

  def charAt(rel: Int): Char =
    require(rel >= 0 && rel < remaining, "charAt outside cursor window")
    origin.charAt(pos + rel)

  private[parser] def sliceString(relFrom: Int, relTo: Int): String =
    require(
      relFrom >= 0 && relTo >= relFrom && relTo <= remaining,
      "sliceString outside cursor window"
    )
    origin.substring(pos + relFrom, pos + relTo)

  def startsWith(lit: String): Boolean =
    val n = lit.length
    pos + n <= lim && origin.startsWith(lit, pos)

  def skipHSpace(): Unit =
    while pos < lim && (origin.charAt(pos) == ' ' || origin.charAt(pos) == '\t') do pos += 1

  def skipNewlines(): Unit =
    while pos < lim && origin.charAt(pos) == '\n' do pos += 1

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

  /** One physical line. An empty window is an empty line (`Right("")`), not an error. */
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

  /** Window inside `[base, lim)`. `from`/`until` are clamped to that range and
    * may begin before current `pos`, but not before this cursor's `base`.
    */
  private[parser] def absoluteWindow(from: Int, until: Int): Cursor =
    val lo = from.max(base).min(lim)
    val hi = until.max(lo).min(lim)
    new Cursor(origin, lo, hi, lo)

  /** Move forward by `n` characters. `n` must fit in the remaining window
    * (`0 <= n <= remaining`). To consume the rest, use `advance(remaining)`.
    */
  def advance(n: Int): Unit =
    require(n >= 0 && n <= remaining, "advance outside cursor window")
    pos += n

  private[parser] def advanceToEnd(): Unit = pos = lim

  /** Roll the cursor back to a previously saved [[absolutePos]] in this window.
    * `saved` must come from this cursor before the parse being undone.
    */
  private[mckey_lib] def restore(saved: Int): Unit =
    require(saved >= base && saved <= lim, "restore out of window")
    pos = saved

  /** Isolate the fragment before `pat`. The sub-cursor's base is the fragment
    * start, not this cursor's base. `pat` is consumed on this cursor.
    */
  def takeUntilWindow(pat: String): Either[ParseError, Cursor] =
    if pat.isEmpty then Left(error("stop literal must be non-empty (use :glued for no separator)"))
    else
      val i = indexOfInWindow(pat)
      if i < 0 then
        Left(error(s"expected to find ${Cursor.preview(pat)} in ${Cursor.preview(peek(40), 40)}"))
      else
        val sub = new Cursor(origin, pos, i)
        pos = i + pat.length
        Right(sub)

  /** Trailing newlines are allowed (AoC files always end with LF). */
  def expectEnd(): Either[ParseError, Unit] =
    skipNewlines()
    if !isEmpty then Left(error(s"unexpected trailing input: ${Cursor.preview(peek(40), 40)}"))
    else Right(())

  /** Nothing may remain, including a trailing newline. */
  def expectEndExact(): Either[ParseError, Unit] =
    if !isEmpty then Left(error(s"unexpected trailing input: ${Cursor.preview(peek(40), 40)}"))
    else Right(())

  private def indexOfInWindow(pat: String): Int =
    val i = origin.indexOf(pat, pos)
    if i >= 0 && i + pat.length <= lim then i else -1

object Cursor:
  def apply(input: String): Cursor =
    val normalized = normalizeNewlines(input)
    new Cursor(normalized, 0, normalized.length, 0)

  /** Single CRLF/CR → LF conversion used by every parse path. */
  def normalizeNewlines(s: String): String =
    if s.indexOf('\r') < 0 then s
    else s.replace("\r\n", "\n").replace('\r', '\n')

  def preview(s: String, max: Int = 16): String =
    val shown =
      s.take(max).flatMap:
        case '\n' => "\\n"
        case '\r' => "\\r"
        case '\t' => "\\t"
        case '\\' => "\\\\"
        case '"'  => "\\\""
        case ch if ch.isControl =>
          f"\\u${ch.toInt}%04x"
        case ch =>
          ch.toString
    val suffix = if s.length > max then "…" else ""
    s"\"$shown$suffix\""

  /** 1-based line and column at `index`. Scans from the start of `s`. */
  def lineColAt(s: String, index: Int): (Int, Int) =
    val at = index.min(s.length).max(0)
    var line = 1
    var col = 1
    var i = 0
    while i < at do
      if s.charAt(i) == '\n' then
        line += 1
        col = 1
      else col += 1
      i += 1
    (line, col)
