package aoc_lib.parser

import aoc_lib.aoc_sol.AOCError

import scala.annotation.tailrec
import scala.compiletime.{constValueTuple, erasedValue, summonInline}
import scala.deriving.Mirror
import scala.util.matching.Regex

private val LineSepRegex = "\\r?\\n"
private val BlockSepRegex = "(?:\\r?\\n){2}"
private val NumRegex = """-?\d+"""

// ============================================================================
// 1. СТРУКТУРА ОШИБОК И БАЗОВЫЙ ТИП ПАРСЕРА
// ============================================================================

/** Контекст ошибки. Автоматически накапливает путь (path) при рекурсивном спуске. */
case class ParserError(msg: String, path: String = "") {
  override def toString: String =
    if path.isEmpty then s"Error: $msg" else s"Error at $path: $msg"

  def prepend(section: String): ParserError =
    copy(path = if path.isEmpty then section else s"$section.$path")
}

type Parsed[A] = Either[ParserError, A]

extension [A](parsed: Parsed[A])
  def toEResult: Either[AOCError, A] =
    parsed.left.map(err => AOCError.ParseError(err.toString))

trait Parser[+A]:
  self =>
  def parse(s: String): Parsed[A]

  /** Применяет функцию к результату парсинга (для трансформации данных на лету). */
  def map[B](f: A => B): Parser[B] = s => self.parse(s).map(f)

  /** Пытается применить текущий парсер, при неудаче — переключается на альтернативный. */
  infix def or[B >: A](other: Parser[B]): Parser[B] = s =>
    self.parse(s) match
      case Right(value) => Right(value)
      case Left(_)      => other.parse(s)

  def |[B >: A](other: Parser[B]): Parser[B] = self.or(other)


object Parser:
  // ============================================================================
  // 2. БАЗОВЫЕ ПРИМИТИВЫ
  // ============================================================================
  given Parser[Int]    = s => s.trim.toIntOption.toRight(ParserError(s"'$s' is not Int"))
  given Parser[Long]   = s => s.trim.toLongOption.toRight(ParserError(s"'$s' is not Long"))
  given Parser[Double] = s => s.trim.toDoubleOption.toRight(ParserError(s"'$s' is not Double"))
  given Parser[String] = s => Right(s.trim)

  given Parser[BigInt] = s =>
    val trimmed = s.trim
    try Right(BigInt(trimmed))
    catch case _: NumberFormatException => Left(ParserError(s"'$trimmed' is not BigInt"))

  given Parser[Boolean] = s =>
    s.trim.toLowerCase match
      case "true"  | "1" => Right(true)
      case "false" | "0" => Right(false)
      case other   => Left(ParserError(s"'$other' is not Boolean"))

  /** Мягкий парсер Char: падает только на пустой строке, иначе берет первый символ. */
  given Parser[Char] = s =>
    if s.isEmpty then Left(ParserError("Char on empty string"))
    else Right(s.head)

  // ============================================================================
  // 3. КОМБИНАТОРЫ СТРУКТУРЫ ФАЙЛА (Построчно и по блокам)
  // ============================================================================

  /** Применяет парсер к каждой строке текста отдельно. */
  def lines[A](using p: Parser[A]): Parser[List[A]] = s =>
    traverse(s.split(LineSepRegex).map(_.trim).filterNot(_.isEmpty).toList, idx => s"Lines[$idx]")

  /** Разрезает текст на крупные блоки по двойному переносу строки (\n\n). */
  def blocks[A](using p: Parser[A]): Parser[List[A]] = s =>
    traverse(s.split(BlockSepRegex).map(_.trim).filterNot(_.isEmpty).toList, idx => s"Block[$idx]")

  // ============================================================================
  // 4. ГЛАВНЫЕ МЕТОДЫ РАЗБОРА СТРОК И ДЕРИВАЦИИ
  // ============================================================================

  /** Разделяет строку по регулярному выражению в список элементов.
    * По умолчанию фильтрует пустые токены (двойные пробелы и т.д.). */
  def splitSeq[A](regex: String, keepEmpty: Boolean = false)(using p: Parser[A]): Parser[List[A]] = s =>
    val parts = s.split(regex).map(_.trim)
    val filtered = if keepEmpty then parts else parts.filterNot(_.isEmpty)
    traverse(filtered.toList, idx => s"Split[$idx]")

  /** Вытаскивает абсолютно ВСЕ совпадения регулярного выражения в список элементов. */
  def matchedSeq[A](regex: Regex)(using p: Parser[A]): Parser[List[A]] = s =>
    traverse(regex.findAllMatchIn(s).map(_.matched).toList, idx => s"Match[$idx]")

  /** Преобразовывает коллекцию в case class (типы T полей класса должны поддерживать Parse[T])
    * Поля для преобразования выделяются разделителем, также есть возможность оставить пустые поля */
//  inline def splitAs[T <: Product](delim: String, keepEmpty: Boolean = false)(using p: Mirror.ProductOf[T]): Parser[T] = s =>
//    val labels = constValueTuple[p.MirroredElemLabels].productIterator.toList.map(_.toString)
//    val parts = s.split(delim).map(_.trim)
//    val tokens = if keepEmpty then parts.toList else parts.filterNot(_.isEmpty).toList
//    parseFields[p.MirroredElemTypes](tokens, labels).map(p.fromProduct)

  inline def splitAs[T](delim: String, keepEmpty: Boolean = false)(using p: scala.deriving.Mirror.Of[T]): Parser[T] = s =>
    val labels = constValueTuple[p.MirroredElemLabels].productIterator.toList.map(_.toString)
    val parts = s.split(delim).map(_.trim)
    val tokens = if keepEmpty then parts.toList else parts.filterNot(_.isEmpty).toList
    // Кастуем Mirror к ProductOf, так как на этапе рантайма сборка из кортежа эквивалентна
    val prodMirror = p.asInstanceOf[scala.deriving.Mirror.ProductOf[T]]
    parseFields[p.MirroredElemTypes](tokens, labels).map(prodMirror.fromProduct)

  /** Преобразовывает строку в case class (типы T полей класса должны поддерживать Parse[T])
   * Поля для преобразования выделяются регулярным выражением */
//  inline def matchedAs[T <: Product](regex: Regex)(using p: Mirror.ProductOf[T]): Parser[T] = s =>
//    val labels = constValueTuple[p.MirroredElemLabels].productIterator.toList.map(_.toString)
//    regex.unapplySeq(s.trim)
//      .toRight(ParserError(s"Regex did not match input"))
//      .flatMap(groups => parseFields[p.MirroredElemTypes](groups, labels))
//      .map(p.fromProduct)

  inline def matchedAs[T](regex: Regex)(using p: scala.deriving.Mirror.Of[T]): Parser[T] = s =>
    val labels = constValueTuple[p.MirroredElemLabels].productIterator.toList.map(_.toString)
    regex.unapplySeq(s.trim)
      .toRight(ParserError(s"Regex did not match input"))
      .flatMap(groups => parseFields[p.MirroredElemTypes](groups, labels))
      .map(p.asInstanceOf[scala.deriving.Mirror.ProductOf[T]].fromProduct)
  
  // ============================================================================
  // 5. ВСТРОЕННЫЕ ЧИСЛОВЫЕ ПЫЛЕСОСЫ ДЛЯ АОС
  // ============================================================================
  /** Находит любые целые числа Int (включая отрицательные) в грязном тексте. */
  def ints: Parser[List[Int]] = matchedSeq[Int](NumRegex.r)

  /** Находит любые целые числа Long (включая отрицательные) в грязном тексте. */
  def longs: Parser[List[Long]] = matchedSeq[Long](NumRegex.r)

  // ============================================================================
  // ОБХОД КОЛЛЕКЦИЙ ДЛЯ ПРЕОБРАЗОВАНИЯ C[PARSED[T]] => PARSED[C[T]]
  // ============================================================================
  private def traverse[A](items: List[String], context: Int => String)(using p: Parser[A]): Parsed[List[A]] =
    @tailrec
    def loop(remaining: List[(String, Int)], parsed: List[A]): Parsed[List[A]] =
      remaining match
        case Nil => Right(parsed.reverse)
        case (item, idx) :: tail =>
          p.parse(item).left.map(_.prepend(context(idx))) match
            case Right(value) => loop(tail, value :: parsed)
            case Left(error)  => Left(error)

    loop(items.zipWithIndex, Nil)

  // ============================================================================
  // PRIVATE МАКРОС-ХЕЛПЕР ДЛЯ СБОРКИ ПОЛЕЙ ТИПОВ
  // ============================================================================
  private inline def parseFields[T <: Tuple](data: List[String], labels: List[String]): Parsed[Tuple] =
    inline erasedValue[T] match
      case _: EmptyTuple => Right(EmptyTuple)
      case _: (t *: ts) =>
        val label = labels.headOption.getOrElse("_")
        if (data.isEmpty) Left(ParserError(s"Missing field '$label'"))
        else
          for {
            head <- summonInline[Parser[t]].parse(data.head).left.map(_.prepend(label))
            tail <- parseFields[ts](data.tail, labels.tail)
          } yield head *: tail
