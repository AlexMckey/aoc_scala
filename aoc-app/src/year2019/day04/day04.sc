import mckey_lib.collection.IterableOps.slidingPairs
import mckey_lib.collection.VectorOps.groupWhen

def neverDecreases(password: String): Boolean =
  password.slidingPairs.forall(_ <= _)

def hasAdjacentPair(password: String): Boolean =
  password.slidingPairs.exists(_ == _)

def hasExactPair(password: String): Boolean =
  password.toVector.groupWhen(_ == _).exists(_.size == 2)

def isValidPart1(num: Int): Boolean =
  val password = num.toString
  password.length == 6 &&
    password.forall(_.isDigit) &&
    neverDecreases(password) &&
    hasAdjacentPair(password)

def isValidPart2(num: Int): Boolean =
  isValidPart1(num) && hasExactPair(num.toString)

val part1Samples = List(
  111111 -> true,
  223450 -> false,
  123789 -> false,
)

val part2Samples = List(
  112233 -> true,
  123444 -> false,
  111122 -> true,
)

part1Samples.map((num, expected) => num -> (isValidPart1(num) == expected))
part2Samples.map((num, expected) => num -> (isValidPart2(num) == expected))
