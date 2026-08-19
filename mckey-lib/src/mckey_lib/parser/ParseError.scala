package mckey_lib.parser

/** Error produced by [[Parse]] with optional 1-based line/column, field path, and source snippet. */
final case class ParseError(
    message: String,
    line: Int = 1,
    col: Int = 1,
    path: String = "",
    snippet: String = ""
):
  def inField(field: String): ParseError =
    copy(path = if path.isEmpty then field else s"$field.$path")

  override def toString: String =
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
    new ParseError(message)

  def at(line: Int, col: Int, message: String, snippet: String = ""): ParseError =
    new ParseError(message, line, col, "", snippet)

  /** Keep long lines readable; return the shown text and a 1-based caret column in that text. */
  private[parser] def fitSnippet(line: String, col: Int, max: Int = 80): (String, Int) =
    if line.length <= max then (line, col)
    else
      val idx = (col - 1).max(0).min(line.length)
      val start = (idx - max / 3).max(0)
      val end = (start + max).min(line.length)
      val prefix = if start > 0 then "…" else ""
      val suffix = if end < line.length then "…" else ""
      val shown = prefix + line.substring(start, end) + suffix
      val caretCol = idx - start + prefix.length + 1
      (shown, caretCol)
