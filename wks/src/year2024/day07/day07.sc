val sampleInput =
  """190: 10 19
    |3267: 81 40 27
    |83: 17 5
    |156: 15 6
    |7290: 6 8 6 15
    |161011: 16 10 13
    |192: 17 8 14
    |21037: 9 7 18 13
    |292: 11 6 16 20""".stripMargin

enum Op:
  case Add, Mul, Concat

import Op.*

def calc(op: Op, a: Long, b: Long): Long =
  op match
    case Add    => a + b
    case Mul    => a * b
    case Concat => s"$a$b".toLong

case class Equation(res: Long, args: List[Long]):
  def check(ops: IndexedSeq[Op]): Boolean =
    def rec(acc: Long, remaining: List[Long]): Boolean =
      remaining match
        case Nil => acc == res
        case arg :: tail =>
          ops.exists(op => rec(calc(op, acc, arg), tail))

    args match
      case first :: rest => rec(first, rest)
      case Nil           => false

val equations =
  sampleInput.linesIterator.map:
    case s"$res: $args" =>
      Equation(res.toLong, args.split(" ").map(_.toLong).toList)
  .toList

val part1 = equations.filter(_.check(IndexedSeq(Add, Mul))).map(_.res).sum
val part2 = equations.filter(_.check(IndexedSeq(Add, Mul, Concat))).map(_.res).sum

assert(part1 == 3749L)
assert(part2 == 11387L)
