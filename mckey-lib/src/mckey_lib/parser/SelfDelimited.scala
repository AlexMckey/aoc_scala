package mckey_lib.parser

/** Compile-time marker: [[Parse]] for `A` stops on its own, without a following
  * template literal.
  *
  * `@fmt` uses this to decide whether `{a}{b}` is legal. A `Parse[A]` instance
  * is not enough — `Boolean`, `Word`, `Line`, `Rest`, grids, collections, and
  * derived word-matching enums need a boundary.
  *
  * Self-delimited does **not** mean adjacent fields are unambiguous when their
  * lexical languages overlap. `{a}{b}` for two `Int`s compiles, but `"12"` is
  * consumed entirely by the first field. Derivation warns for known adjacent
  * numeric pairs (`Int` / `Long` / `BigInt` / `Double` / `Digits` / `Bits`).
  * `{dir}{count}` is not warned. There is no general ambiguity check for
  * custom leaves. Use a literal boundary (`{a},{b}`) when the split is not
  * determined by the first maximal token.
  * The same applies to `{x}e{n}` with `Double` (`1e2` is one exponent token)
  * and to neighbouring `Digits` / `Bits` runs.
  *
  * Built-in numeric leaves, `Char`, `Digits`, `Bits`, `Dir`, and `Pos` provide
  * this given. Custom leaves that truly self-delimit can opt in:
  *
  * ```scala
  * object HexId:
  *   given Parse[HexId] = Parse.regex("[0-9a-fA-F]+".r, "hex id").map(HexId(_))
  *   given SelfDelimited[HexId] = SelfDelimited.instance
  * ```
  */
trait SelfDelimited[A]

object SelfDelimited:
  def instance[A]: SelfDelimited[A] = new SelfDelimited[A] {}

  given SelfDelimited[Int] = instance
  given SelfDelimited[Long] = instance
  given SelfDelimited[Double] = instance
  given SelfDelimited[BigInt] = instance
  given SelfDelimited[Char] = instance
