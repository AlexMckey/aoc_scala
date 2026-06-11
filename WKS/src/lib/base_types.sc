import scala.compiletime.{erasedValue, summonInline}
import scala.deriving.Mirror
import scala.reflect.ClassTag
import scala.util.matching.Regex

trait Read[A]:
  def read(s: String): A

object Read:
  // Базовые парсеры для примитивных типов
  given Read[Int] = _.toInt

  given Read[Long] = _.toLong

  given Read[BigInt] = BigInt(_)

  given Read[String] = identity

  given Read[Char] = input =>
    if input.length == 1 then input.head
    else throw new IllegalArgumentException(s"Unable to parse $input into a Char")

  given Read[Double] = _.toDouble

trait ReadSeq[C[_]]:
  def readSeq[A : Read : ClassTag](input: Array[String]): C[A]

object ReadSeq:
  given ReadSeq[List] with
    def readSeq[A : Read : ClassTag](input: Array[String]): List[A] =
      input.map(summon[Read[A]].read).toList

  given ReadSeq[Vector] with
    def readSeq[A : Read : ClassTag](input: Array[String]): Vector[A] =
      input.map(summon[Read[A]].read).toVector

  given ReadSeq[Array] with
    def readSeq[A: Read : ClassTag](input: Array[String]): Array[A] =
      input.map(summon[Read[A]].read)

  given ReadSeq[Set] with
    def readSeq[A: Read : ClassTag](input: Array[String]): Set[A] =
      input.map(summon[Read[A]].read).toSet

  given ReadSeq[Iterator] with
    def readSeq[A: Read : ClassTag](input: Array[String]): Iterator[A] =
      input.map(summon[Read[A]].read).iterator

trait ReadProduct[T <: Product]:
  def read(input: Array[String]): T

//noinspection ConvertExpressionToSAM
object ReadProduct:
  inline given derived[T <: Product](using m: Mirror.ProductOf[T]): ReadProduct[T] =
    new ReadProduct[T]:
      def read(input: Array[String]): T =
        m.fromProduct(fold[m.MirroredElemTypes](input))

  private inline def fold[T <: Tuple](input: Array[String]): Tuple =
    inline erasedValue[T] match
      case _: EmptyTuple => EmptyTuple
      case _: (t *: ts)  => summonInline[Read[t]].read(input.head) *: fold[ts](input.tail)

  /** Парсит коллекцию, разделяя строку по разделителю */
  def splitBy[C[_] : ReadSeq as rs, T: Read : ClassTag](delimiter: String): Read[C[T]] =
    input => rs.readSeq[T](input.split(delimiter).filterNot(_.isEmpty))

  /** Парсит коллекцию, разделяя строку регулярным выражением */
  def splitByRegex[C[_] : ReadSeq as rs, T: Read : ClassTag](regex: Regex): Read[C[T]] =
    input => rs.readSeq[T](regex.split(input).filterNot(_.isEmpty))

  /** Парсит коллекцию из всех совпадений регулярного выражения */
  def allMatched[C[_] : ReadSeq as rs, T: Read : ClassTag](regex: Regex): Read[C[T]] =
    input => rs.readSeq[T](regex.findAllMatchIn(input).map(_.matched).toArray)


trait ReadTuple[T <: Tuple]:
  def read(input: List[String]): T

//noinspection ConvertExpressionToSAM
object ReadTuple:
  given ReadTuple[EmptyTuple] = new ReadTuple[EmptyTuple] {
    def read(values: List[String]): EmptyTuple = {
      if (values.isEmpty) EmptyTuple
      else throw new IllegalArgumentException("EmptyTuple expected")
    }
  }

  // Рекурсивный случай: голова + хвост
  given [H, T <: Tuple](using readH: Read[H], readT: ReadTuple[T]): ReadTuple[H *: T] =
  new ReadTuple[H *: T]:
    def read(values: List[String]): H *: T =
      values match
        case Nil => throw new IllegalArgumentException("Tuple expected")
        case head :: tail => readH.read(head) *: readT.read(tail)

    /** Парсит кортеж, разделяя строку по разделителю */
    def splitBy[T <: Tuple : ReadTuple as rp](delimiter: String): Read[T] =
      input => rp.read(input.split(delimiter).filterNot(_.isEmpty).toList)

    /** Парсит кортеж из групп регулярного выражения */
    def fromRegex[T <: Tuple : ReadTuple as rp](regex: Regex): Read[T] =
      input =>
        regex.unapplySeq(input) match
          case Some(groups) => rp.read(groups)
          case None => throw new IllegalArgumentException(s"Regex '${regex.regex}' did not match '$input'")

    /** Парсит кортеж из всех совпадений регулярного выражения */
    def allMatched[T <: Tuple : ReadTuple as rp](regex: Regex): Read[T] =
      input => rp.read(regex.findAllMatchIn(input).map(_.matched).toList)
      
type Parsed[A] = Either[String, A]
      
trait Parser[A]:
  def parse(s: String): Parsed[A]