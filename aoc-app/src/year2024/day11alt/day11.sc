import mckey_lib.memo.{Cache, Memo}
import mckey_lib.parser.Parser

type Input = List[Long]

given Parser[Input] = Parser.longs

object EvenDigitLong:
  def unapply(stone: Long): Option[(Long, Long)] =
    val digits = stone.toString
    Option.when(digits.length % 2 == 0):
      digits.splitAt(digits.length / 2) match
        case (left, right) => left.toLong -> right.toLong

def countBlinkedStones(stones: List[Long], blinks: Int): Long =
  given Cache[(Long, Int), Long] = Cache.empty

  val count = Memo.recursive[(Long, Int), Long]: (key, recurse) =>
    key match
      case (_, 0) => 1L
      case (0L, remaining) => recurse(1L -> (remaining - 1))
      case (EvenDigitLong(left, right), remaining) =>
        recurse(left -> (remaining - 1)) + recurse(right -> (remaining - 1))
      case (stone, remaining) =>
        recurse((stone * 2024L) -> (remaining - 1))

  stones.map(stone => count(stone -> blinks)).sum

val sample = summon[Parser[Input]].parse("125 17").toOption.get
val oneBlink = summon[Parser[Input]].parse("0 1 10 99 999").toOption.get

assert(countBlinkedStones(sample, 6) == 22L)
assert(countBlinkedStones(sample, 25) == 55312L)
assert(countBlinkedStones(oneBlink, 1) == 7L)
