package mckey_lib.parser

/** Error produced by [[Parse]]. Line, column, and snippet are computed only when shown.
  *
  * `source = None` is a detached semantic error (`ParseError("invalid turn")`) and
  * is not shown as position `1:1`. `source = Some("")` is a real empty input.
  */
final case class ParseError private (
    message: String,
    offset: Int,
    source: Option[String],
    path: String = "",
    committed: Boolean = false
):
  lazy val lineCol: (Int, Int) = source match
    case Some(text) => Cursor.lineColAt(text, offset)
    case None       => (1, 1)

  lazy val snippet: String = source match
    case Some(text) => ParseError.currentLineAt(text, offset)
    case None       => ""

  def line: Int = lineCol._1

  def col: Int = lineCol._2

  def inField(field: String): ParseError =
    val next =
      if path.isEmpty then field
      else if path.startsWith("[") then s"$field$path"
      else s"$field.$path"
    copy(path = next)

  def withMessage(next: String): ParseError = copy(message = next)

  def withPath(next: String): ParseError = copy(path = next)

  /** Mark this failure as committed: `|` / `.opt` must not try another branch. */
  def asCommitted: ParseError = copy(committed = true)

  /** Mark this failure as empty: `|` / `.opt` may retry from the same cursor. */
  def asEmpty: ParseError = copy(committed = false)

  /** Attach this error to `source` at `offset` if it has no source yet. */
  def positionedIfDetached(source: String, offset: Int): ParseError =
    this.source match
      case Some(_) => this
      case None    => ParseError.at(source, offset, message).withPath(path).copy(committed = committed)

  override def toString: String =
    source match
      case None =>
        val where = if path.isEmpty then "" else s" ($path)"
        s"parse error$where: $message"
      case Some(_) =>
        val loc = s"$line:$col"
        val where = if path.isEmpty then loc else s"$loc ($path)"
        val head = s"parse error at $where: $message"
        if snippet.isEmpty then head
        else
          val (shown, caretCol) = ParseError.fitSnippet(snippet, col)
          val caret = " " * (caretCol - 1).max(0) + "^"
          s"$head\n$shown\n$caret"

object ParseError:
  def apply(message: String): ParseError =
    new ParseError(message, 0, None)

  def at(source: String, offset: Int, message: String): ParseError =
    new ParseError(
      message,
      offset.max(0).min(source.length),
      Some(source)
    )

  private[parser] def currentLineAt(source: String, offset: Int): String =
    if source.isEmpty then ""
    else
      val at = offset.max(0).min(source.length)
      var lo = at
      while lo > 0 && source.charAt(lo - 1) != '\n' do lo -= 1
      var hi = at
      while hi < source.length && source.charAt(hi) != '\n' do hi += 1
      source.substring(lo, hi)

  /** Keep long lines readable; return the shown text and a 1-based caret column in that text. */
  private[parser] def fitSnippet(line: String, col: Int, max: Int = 80): (String, Int) =
    val safeCol = col.max(1)
    if line.length <= max then (line, safeCol.min(line.length + 1))
    else
      val idx = (safeCol - 1).min(line.length)
      val preferredStart = (idx - max / 3).max(0)
      val start = preferredStart.min((line.length - max).max(0))
      val end = (start + max).min(line.length)
      val prefix = if start > 0 then "…" else ""
      val suffix = if end < line.length then "…" else ""
      val shown = prefix + line.substring(start, end) + suffix
      val caretCol = (idx - start + prefix.length + 1).max(1)
      (shown, caretCol)
