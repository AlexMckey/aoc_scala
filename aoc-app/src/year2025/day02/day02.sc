import mckey_lib.ops.StringOps.L

import mckey_lib.parser.Parser
import Parser.{*, given}

import scala.collection.immutable.NumericRange

val s1 = "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,\n1698522-1698528,446443-446449,38593856-38593862,565653-565659,\n824824821-824824827,2121212118-2121212124"
val s = s1.replaceAll("\n","")
type R = (l: Long, r: Long)
val rs1: Array[R] = s.split(",").map:
  case s"${L(l)}-${L(r)}" => l -> r


val is: Array[NumericRange[Long]] = rs1.map(a => a.l to a.r)

case class IDRange(l: Long, r: Long):
  def genInvalidId: Iterator[Long] =
    Iterator.iterate(ls.toLong)(_ + 1)
      .map(c => s"$c$c".toLong )
      .filter(_ >= l)
      .takeWhile(_ <= r)
  private def ls: String =
    val s = l.toString
    s.substring(0, s.length/2)

type DataType = List[IDRange]
given idr: Parser[IDRange] = Parser.splitAs("-")
given given_read: Parser[DataType] = Parser.splitSeq(",")
val rs = given_read.parse(s).getOrElse(List.empty)

rs.head.genInvalidId.toList
rs(1).genInvalidId.toList
rs(2).genInvalidId.toList
rs(3).genInvalidId.toList
rs(4).genInvalidId.toList
rs(5).genInvalidId.toList

rs.flatMap(_.genInvalidId).sum

def digits(num: Long) = {
  @scala.annotation.tailrec
  def run(num: Long, digits: Int): Int =
    if num > 0
    then run(num / 10, digits + 1)
    else digits

  run(math.abs(num), 0)
}

digits(1188511890)
BigDecimal(1188511890).precision

val MaxLen = 10
val ids = for
  i <- 1 to 99_999
  d = digits(i)
  j <- 2 to 10 / d
  s = i.toString * j
  if s.length <= MaxLen+1
yield s.toLong
ids.length
ids.contains(4444444)
ids.filter(id => is.exists(_.contains(id))).toSet.sum

val ss = s.split(',')
val s0 = ss(0)

val pp = Parser.splitAs[(Long, Long)]("-").map(_.to(_))
pp.parse(s0)
//pp.parse(s0).map(pair => pair._1 to pair._2)
s0.split("""(\d+)-(\d+)""").map(_.toLong)//.map{case Array(l,r) => Range.Long(l,r)}