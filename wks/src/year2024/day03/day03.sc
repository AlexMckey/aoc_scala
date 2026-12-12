import scala.util.matching.Regex.Match

val part1Sample =
  "xmul(2,4)%&mul[3,7]!@^do_not_mul(5,5)+mul(32,64]then(mul(11,8)mul(8,5))"

val part2Sample =
  "xmul(2,4)&mul[3,7]!^don't()_mul(5,5)+mul(32,64](mul(11,8)undo()?mul(8,5))"

val instructionRegex = """mul\((\d{1,3}),(\d{1,3})\)|do\(\)|don't\(\)""".r

val matches = instructionRegex.findAllMatchIn(part2Sample).toList

def product(m: Match): Option[Int] =
  Option.when(m.matched.startsWith("mul")):
    m.group(1).toInt * m.group(2).toInt

val part1Check = instructionRegex.findAllMatchIn(part1Sample).flatMap(product).sum

val part2Check =
  matches.foldLeft(0 -> true):
    case ((sum, _), m) if m.matched == "do()" => sum -> true
    case ((sum, _), m) if m.matched == "don't()" => sum -> false
    case ((sum, enabled), m) if enabled => (sum + product(m).getOrElse(0)) -> enabled
    case (state, _) => state
  ._1
