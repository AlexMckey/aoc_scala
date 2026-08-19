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
  *  - `{name}` — field (a collection uses the Layer-1 ladder on this window)
  *  - `{name?}` — optional field; type must be `Option[…]`
  *  - `{name:spec}` — collection field; `spec` is [[Sep]] (`ws`, `nl`, `blank`, `glued`, or a literal)
  *  - `~` — optional whitespace (`\s*`)
  *  - other text — literal (pure whitespace runs match `\s+`)
  *  - `{{` / `}}` — literal braces
  *
  * Multiline templates with `|` margins are stripMargin'd at compile time.
  */
class fmt(val template: String) extends StaticAnnotation
