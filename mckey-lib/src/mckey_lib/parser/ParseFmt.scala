package mckey_lib.parser

import scala.annotation.StaticAnnotation

/** Format template for [[Parse]] product derivation.
  *
  * ```scala
  * @fmt("{from}-{to}")
  * case class Range(from: Int, to: Int) derives Parse
  *
  * @fmt("Game {id}: {rounds:; }")
  * case class Game(id: Int, rounds: List[Round]) derives Parse
  * ```
  *
  * Template grammar:
  *  - `{name}` — field; a collection needs an explicit `:spec` (`:hws`, `:line`, `:blocks`, `:glued`, `:comma`, or a literal)
  *  - `{name:spec}` — collection field; `spec` is [[Sep]]
  *  - quoted spec `'…'` or `"…"` — exact separator; `\\n` `\\t` `\\\\` are escapes (`\\r` is rejected).
  *    Braces in a spec must be quoted (`{items:'}'}`, `{items:"}"}`).
  *  - unbounded field (`Word` / `Line` / `Rest` / `Boolean` / grid / collection, or any
  *    type without [[SelfDelimited]]) — must be last, or followed immediately by a
  *    non-empty literal (`~` is not a boundary). Isolation uses the first exact
  *    occurrence of that literal.
  *  - [[SelfDelimited]] does not split overlapping tokens: `{a}{b}` for two `Int`s
  *    is legal, but `"12"` is one number. Derivation warns for known adjacent
  *    numeric pairs. `{dir}{count}` is allowed. Put a literal between overlapping
  *    numeric fields.
  *  - `~` — optional horizontal whitespace (space / tab)
  *  - `~~` — literal `~`
  *  - other text — exact literal, including whitespace as written
  *  - `{{` / `}}` — literal braces
  *
  * Multiline templates: one leading and one trailing newline of the template
  * are stripped. CRLF in the template is normalized to LF (same as input).
  * Remaining whitespace is significant. `stripMargin` runs only when
  * `margin = true` (2024/13-style `|` lines). A leading `|` is otherwise a
  * literal character of the template.
  */
class fmt(val template: String, val margin: Boolean = false) extends StaticAnnotation
