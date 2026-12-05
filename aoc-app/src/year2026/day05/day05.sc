import mckey_lib.parser.{Parse, fmt}
import mckey_lib.typeclasses.{IntAddMonoid, suml}

import scala.annotation.tailrec

val s = "[9] [*9] [/2] [1->9] [oct] [bksp]"

enum Keyboard derives Parse:
  @fmt("[{d}]")
  case Dig(d: Int)
  @fmt("[*{d}]")
  case Mul(d: Int)
  @fmt("[/{d}]")
  case Div(d: Int)
  @fmt("[{d1}->{d2}]")
  case Rep(d1: Int, d2: Int)
  @fmt("[oct]")
  case Oct
  @fmt("[bksp]")
  case Bksp

  def eval(v: Int): Int = this match {
    case Dig(d) => if v == 0 then d else v * 10 + d
    case Mul(d) => v * d
    case Div(d) => v / d
    case Rep(d1, d2) => v.toString.replace(d1.toString.head, d2.toString.head).toInt
    case Oct => v.toOctalString.toInt
    case Bksp => if v > 10 then v / 10 else 0
  }

import Keyboard.*

val is = summon[Parse[List[Keyboard]]].parse(s).getOrElse(List.empty)

123.toOctalString.toInt.toOctalString
Dig(2).eval(Dig(1).eval(0))

val prog1: List[Keyboard] = List(Dig(1), Dig(2), Dig(3), Oct, Oct)
prog1.foldLeft(0)( (acc, p) => p.eval(acc))

val prog2: List[Keyboard] = List(Dig(2), Dig(6), Bksp, Bksp)
prog2.foldLeft(0)( (acc, p) => p.eval(acc))

val prog3: List[Keyboard] = List(Dig(10), Dig(1), Rep(1, 8))
prog3.foldLeft(0)( (acc, p) => p.eval(acc))

val prog4: List[Keyboard] = List(Dig(0), Rep(0, 8))
prog4.foldLeft(0)( (acc, p) => p.eval(acc))

val prog5: List[Keyboard] = List(Dig(118), Div(7), Div(7))
prog5.foldLeft(0)( (acc, p) => p.eval(acc))

val prog6: List[Keyboard] = List(Dig(0), Mul(11))
prog6.foldLeft(0)( (acc, p) => p.eval(acc))

val prog7: List[Keyboard] = List(Dig(123), Mul(11))
prog7.foldLeft(0)( (acc, p) => p.eval(acc))

val ps = for
  a <- is
  b <- is
  c <- is
yield List(a, b, c)
val ns = ps.map(_.foldLeft(0)( (acc, p) => p.eval(acc))).toSet
ns.sum

is.map(_.eval)

def findAllUniqNums(keys: List[Keyboard]): Set[Int] =
  @tailrec
  def rec(nums: Set[Int] = Set(0), acc: Set[Int] = Set.empty): Set[Int] =
    val ns = nums.flatMap(n => keys.map(_.eval(n)))
    val uniq_ns = ns.filterNot(_ > 9999) -- acc
    if uniq_ns.isEmpty then acc else rec(uniq_ns, acc ++ uniq_ns)
  rec()

findAllUniqNums(is).map(_.toLong).sum
