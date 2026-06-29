package mckey_lib.parser

import mckey_lib.aoc_sol.AOCError

import scala.annotation.tailrec
import scala.compiletime.constValueTuple
import scala.compiletime.summonAll
import scala.util.matching.Regex
import scala.NamedTuple as NT
import scala.deriving.Mirror

private val BlockSepRegex = "(?:\\r?\\n){2}"
private val NumRegex = """-?\d+"""

// ============================================================================
// 1. СТРУКТУРА ОШИБОК И БАЗОВЫЙ ТИП ПАРСЕРА
// ============================================================================

/** Контекст ошибки. Автоматически накапливает путь (path) при рекурсивном спуске. */
/** Parser failure with a short message and an optional nested path.
  *
  * Paths are built while composed parsers descend through lines, blocks, regex
  * groups, and case-class fields. For example, `Line[2].y` points to field `y`
  * parsed from the third physical input line.
  */
case class ParserError(msg: String, path: String = "") {
  override def toString: String =
    if path.isEmpty then s"Error: $msg" else s"Error at $path: $msg"

  def prepend(section: String): ParserError =
    copy(path = if path.isEmpty then section else s"$section.$path")
}

type Parsed[A] = Either[ParserError, A]

extension [A](parsed: Parsed[A])
  /** Converts parser errors into the shared AoC solution error type. */
  def toEResult: Either[AOCError, A] =
    parsed.left.map(err => AOCError.ParseError(err.toString))

// ============================================================================
// Typeclass used by splitAs/matchedAs derivation. Public so Scala can legally
// find the derived givens from call sites; users normally don't summon it by hand.
// ============================================================================

sealed trait ParserBuildable[T]:
  val labels:  List[String]
  val parsers: List[Parser[Any]]
  def build(values: List[Any]): T

private final class DerivedParserBuildable[T](
                                                val labels:  List[String],
                                                val parsers: List[Parser[Any]],
                                                buildValue:  List[Any] => T
                                              ) extends ParserBuildable[T]:
  def build(values: List[Any]): T = buildValue(values)

object ParserBuildable:
  inline given fromMirror[T](using m: Mirror.ProductOf[T]): ParserBuildable[T] =
    val lbls = constValueTuple[m.MirroredElemLabels].productIterator.toList.map(_.toString)
    val prss = summonAll[Tuple.Map[m.MirroredElemTypes, Parser]].productIterator
      .toList.asInstanceOf[List[Parser[Any]]]
    DerivedParserBuildable[T](
      lbls,
      prss,
      values => m.fromProduct(values.foldRight[Tuple](EmptyTuple)(_ *: _))
    )

  inline given fromNamedTuple[N <: Tuple, V <: Tuple]: ParserBuildable[NT.NamedTuple[N, V]] =
    val lbls = constValueTuple[N].productIterator.toList.map(_.toString)
    val prss = summonAll[Tuple.Map[V, Parser]].productIterator
      .toList.asInstanceOf[List[Parser[Any]]]
    DerivedParserBuildable[NT.NamedTuple[N, V]](
      lbls,
      prss,
      values => values.foldRight[Tuple](EmptyTuple)(_ *: _).asInstanceOf[NT.NamedTuple[N, V]]
    )

// ============================================================================
// PRIVATE: runtime-обход токенов с набором парсеров.
// Заменяет parseFields. Заодно исправляет "лишние токены игнорируются молча".
// ============================================================================

private def applyParsers(
                          tokens:  List[String],
                          parsers: List[Parser[Any]],
                          labels:  List[String]
                        ): Parsed[List[Any]] =
  applyParsersIndexed(tokens.zipWithIndex, parsers, labels, _ => None)

private def applyParsersIndexed(
                                 tokens:  List[(String, Int)],
                                 parsers: List[Parser[Any]],
                                 labels:  List[String],
                                 context: Int => Option[String]
                               ): Parsed[List[Any]] =
  @tailrec
  def loop(ts: List[(String, Int)], ps: List[Parser[Any]], ls: List[String], acc: List[Any]): Parsed[List[Any]] =
    (ts, ps) match
      case (rest, Nil) =>
        if rest.nonEmpty then Left(ParserError(s"Extra tokens: [${rest.map(_._1).mkString(", ")}]"))
        else Right(acc.reverse)
      case (Nil, _ :: _) =>
        val label = ls.headOption.getOrElse("_")
        Left(ParserError(s"Missing field '$label'", label))
      case ((t, idx) :: trest, p :: prest) =>
        val label = ls.headOption.getOrElse("_")
        val parsed = p.parse(t).left
          .map(_.prepend(label))
          .left.map(error => context(idx).fold(error)(section => error.prepend(section)))
        parsed match
          case Left(err)    => Left(err)
          case Right(value) => loop(trest, prest, ls.tail, value :: acc)
  loop(tokens, parsers, labels, Nil)

private def applyFragmentsAs[T](
                                 fragments: List[(String, Int)],
                                 context: Int => String
                               )(using b: ParserBuildable[T]): Parsed[T] =
  applyParsersIndexed(fragments, b.parsers, b.labels, idx => Some(context(idx))).map(b.build)

/** Small parser typeclass used by AoC solutions and library combinators.
  *
  * A parser consumes a whole `String` fragment and either returns a parsed value
  * or a [[ParserError]]. Combinators in [[Parser]] add path context to nested
  * errors so failures remain readable in larger input schemas.
  */
trait Parser[+A]:
  self =>
  /** Parses one input fragment into `A`. */
  def parse(s: String): Parsed[A]

  /** Применяет функцию к результату парсинга (для трансформации данных на лету). */
  def map[B](f: A => B): Parser[B] = s => self.parse(s).map(f)

  /** Chains parsing with a transformation that may fail. */
  def flatMap[B](f: A => Parsed[B]): Parser[B] = s => self.parse(s).flatMap(f)

  /** Trims the input fragment before passing it to this parser. */
  def trimmed: Parser[A] = s => self.parse(s.trim)

  /** Пытается применить текущий парсер, при неудаче — переключается на альтернативный. */
  infix def or[B >: A](other: Parser[B]): Parser[B] = s =>
    self.parse(s) match
      case Right(value) => Right(value)
      case Left(_)      => other.parse(s)

  /** Symbolic alias for [[or]]. */
  def |[B >: A](other: Parser[B]): Parser[B] = self.or(other)


object Parser:
  /** Turns multiple parsed values into one parsed list, stopping at the first error. */
  def sequence[A](values: IterableOnce[Parsed[A]]): Parsed[List[A]] =
    values.iterator.foldLeft(Right(List.empty[A]): Parsed[List[A]]):
      (result, value) =>
        for
          parsed <- result
          next   <- value
        yield next :: parsed
    .map(_.reverse)

  /** Parses multiple values with the same function. */
  def traverse[A, B](values: IterableOnce[A])(f: A => Parsed[B]): Parsed[List[B]] =
    sequence(values.iterator.map(f))

  // ============================================================================
  // 2. БАЗОВЫЕ ПРИМИТИВЫ
  // ============================================================================
  given Parser[Int] = s =>
    val value = s.trim
    value.toIntOption.toRight(ParserError(s"'$value' is not Int"))

  given Parser[Long] = s =>
    val value = s.trim
    value.toLongOption.toRight(ParserError(s"'$value' is not Long"))

  given Parser[Double] = s =>
    val value = s.trim
    value.toDoubleOption.toRight(ParserError(s"'$value' is not Double"))
  given Parser[String] = s => Right(s)

  given Parser[BigInt] = s =>
    val trimmed = s.trim
    try Right(BigInt(trimmed))
    catch case _: NumberFormatException => Left(ParserError(s"'$trimmed' is not BigInt"))

  given Parser[Boolean] = s =>
    s.trim.toLowerCase match
      case "true"  | "1" => Right(true)
      case "false" | "0" => Right(false)
      case other   => Left(ParserError(s"'$other' is not Boolean"))

  /** Строгий парсер Char: принимает ровно один символ после trim. */
  /** Strict character parser that accepts exactly one character after trim. */
  given Parser[Char] = s =>
    val trimmed = s.trim
    if trimmed.isEmpty then Left(ParserError("Char on empty string"))
    else if trimmed.length == 1 then Right(trimmed.head)
    else Left(ParserError(s"'$trimmed' is not Char"))

  /** Lenient character parser that returns the first non-whitespace character.
    *
    * Use this when an AoC token is intentionally "take the leading marker".
    * The default `Parser[Char]` is stricter and requires exactly one character.
    */
  def charHead: Parser[Char] = s =>
    val trimmed = s.trim
    if trimmed.isEmpty then Left(ParserError("Char on empty string"))
    else Right(trimmed.head)

  // ============================================================================
  // 3. КОМБИНАТОРЫ СТРУКТУРЫ ФАЙЛА (Построчно и по блокам)
  // ============================================================================

  /** Parses every physical line without trimming it. Empty lines are significant. */
  def lines[A](using p: Parser[A]): Parser[List[A]] = s =>
    traverseIndexed(s.linesIterator.zipWithIndex.toList, idx => s"Line[$idx]")

  /** Parses physical lines as fields of a case class, tuple, or named tuple. */
  inline def linesAs[T](using b: ParserBuildable[T]): Parser[T] = s =>
    applyFragmentsAs[T](s.linesIterator.zipWithIndex.toList, idx => s"Line[$idx]")

  /** Parses non-empty physical lines without trimming them. */
  def nonEmptyLines[A](using p: Parser[A]): Parser[List[A]] = s =>
    val indexed = s.linesIterator.zipWithIndex.filterNot((line, _) => line.isEmpty)
    traverseIndexed(indexed.toList, idx => s"Line[$idx]")

  /** Parses non-empty physical lines as fields of a case class, tuple, or named tuple. */
  inline def nonEmptyLinesAs[T](using b: ParserBuildable[T]): Parser[T] = s =>
    val indexed = s.linesIterator.zipWithIndex.filterNot((line, _) => line.isEmpty)
    applyFragmentsAs[T](indexed.toList, idx => s"Line[$idx]")

  /** Splits text by double newline (\n\n) into blocks. Empty blocks are discarded. */
  def blocks[A](using p: Parser[A]): Parser[List[A]] = s =>
    val indexed = s.split(BlockSepRegex, -1)
      .zipWithIndex
      .filterNot { case (block, _) => block.isEmpty }
    traverseIndexed(indexed.toList, idx => s"Block[$idx]")

  /** Parses non-empty blocks as fields of a case class, tuple, or named tuple. */
  inline def blocksAs[T](using b: ParserBuildable[T]): Parser[T] = s =>
    val indexed = s.split(BlockSepRegex, -1)
      .zipWithIndex
      .filterNot { case (block, _) => block.isEmpty }
    applyFragmentsAs[T](indexed.toList, idx => s"Block[$idx]")

  // ============================================================================
  // 4. ГЛАВНЫЕ МЕТОДЫ РАЗБОРА СТРОК И ДЕРИВАЦИИ
  // ============================================================================

  /** Разделяет строку по регулярному выражению в список элементов.
    * По умолчанию фильтрует пустые токены (двойные пробелы и т.д.). */
  /** Splits a fragment by a regex and parses each token with `p`.
    *
    * By default empty tokens are discarded. Set `keepEmpty = true` when empty
    * tokens are meaningful; trailing empty tokens are preserved in that mode.
    */
  def splitSeq[A](regex: String, keepEmpty: Boolean = false)(using p: Parser[A]): Parser[List[A]] = s =>
    val parts = s.split(regex, -1)
    val filtered = if keepEmpty then parts else parts.filterNot(_.isEmpty)
    traverseIndexed(filtered.zipWithIndex.toList, idx => s"Split[$idx]")

  /** Вытаскивает абсолютно ВСЕ совпадения регулярного выражения в список элементов. */
  /** Finds every regex match in the input and parses each matched string. */
  def matchedSeq[A](regex: Regex)(using p: Parser[A]): Parser[List[A]] = s =>
    traverseIndexed(regex.findAllMatchIn(s).map(_.matched).zipWithIndex.toList, idx => s"Match[$idx]")

  /** Преобразовывает коллекцию в case class (типы T полей класса должны поддерживать Parse[T]).
    * Пустые поля сохраняются как значимые токены. */
  /** Splits a string and builds a case class, tuple, or named tuple.
    *
    * Field parsers are summoned from the target field types. Empty fields are
    * significant and are not filtered; use a regex such as `" +"` when repeated
    * delimiters should be treated as one separator.
    */
  inline def splitAs[T](delim: String)(using b: ParserBuildable[T]): Parser[T] = s =>
    val tokens = s.split(delim, -1).toList
    applyParsers(tokens, b.parsers, b.labels).map(b.build)

  /** Преобразовывает строку в case class (типы T полей класса должны поддерживать Parse[T])
   * Поля для преобразования выделяются регулярным выражением */
  /** Matches a regex and builds a case class, tuple, or named tuple from groups.
    *
    * The regex must match the whole input via `Regex.unapplySeq`; each
    * capture group is parsed by the corresponding target field parser.
    */
  inline def matchedAs[T](regex: Regex)(using b: ParserBuildable[T]): Parser[T] = s =>
    regex.unapplySeq(s)
      .toRight(ParserError("Regex did not match input"))
      .flatMap(groups => applyParsers(groups, b.parsers, b.labels))
      .map(b.build)

  // ============================================================================
  // 5. ВСТРОЕННЫЕ ЧИСЛОВЫЕ ПЫЛЕСОСЫ ДЛЯ АОС
  // ============================================================================
  /** Находит любые целые числа Int (включая отрицательные) в грязном тексте. */
  /** Extracts every signed integer from noisy text. */
  def ints: Parser[List[Int]] = matchedSeq[Int](NumRegex.r)

  /** Находит любые целые числа Long (включая отрицательные) в грязном тексте. */
  /** Extracts every signed long integer from noisy text. */
  def longs: Parser[List[Long]] = matchedSeq[Long](NumRegex.r)

  // ============================================================================
  // ОБХОД КОЛЛЕКЦИЙ ДЛЯ ПРЕОБРАЗОВАНИЯ C[PARSED[T]] => PARSED[C[T]]
  // ============================================================================
  private def traverseIndexed[A](items: List[(String, Int)], context: Int => String)(using p: Parser[A]): Parsed[List[A]] =
    @tailrec
    def loop(remaining: List[(String, Int)], acc: List[A]): Parsed[List[A]] =
      remaining match
        case Nil => Right(acc.reverse)
        case (item, idx) :: tail =>
          p.parse(item).left.map(_.prepend(context(idx))) match
            case Right(value) => loop(tail, value :: acc)
            case Left(error)  => Left(error)
    loop(items, Nil)
