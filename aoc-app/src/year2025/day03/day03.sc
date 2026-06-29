import mckey_lib.parser.Parser
import Parser.{*, given}
import mckey_lib.ops.EitherOps.toRight

import scala.annotation.tailrec

type Bank = Array[Int]
type DataType = List[Bank]
given Parser[Bank] = _.map(_.asDigit).toArray.toRight//.toList
given given_read: Parser[DataType] = Parser.lines

val s = "987654321111111\n811111111111119\n234234234234278\n818181911112111"

val bs = given_read.parse(s).getOrElse(List.empty[Bank])

val b = bs(3)
val m1 = b.zipWithIndex.dropRight(1).maxBy(_._1)
val m2 = b.drop(m1._2+1).max
val mb = s"${m1._1}$m2"

def findMaxJoltage(bank: Bank): Int =
  val m1 = bank.zipWithIndex.dropRight(1).maxBy(_._1)
  val m2 = bank.drop(m1._2 + 1).max
  s"${m1._1}$m2".toInt

val js = bs.map(findMaxJoltage)
js.sum

def findMaxJ(bank: Bank, cnt: Int = 12): Long =
  @tailrec
  def rec(b: Bank, idx: Int, acc: List[Int] = List.empty): List[Int] =
    if idx == 0 then b.max +: acc
    else
      val m = b.zipWithIndex.dropRight(idx).maxBy(_._1)
      rec(b.drop(m._2+1), idx-1, m._1 +: acc)
  rec(bank, cnt-1).reverse.mkString.toLong

findMaxJ(bs(1))
findMaxJ(bs(3),2)