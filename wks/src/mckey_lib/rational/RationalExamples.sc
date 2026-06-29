import mckey_lib.rational.*

val rationalExamples = {
  println("=== Exact rational arithmetic ===")

  val first = 1 \ 3
  val second = 2 \ 5

  println(s"Values: $first and $second")
  println(s"Sum: ${Rational.plus(first, second)}")
  println(s"Difference: ${Rational.minus(first, second)}")
  println(s"Product: ${Rational.times(first, second)}")
  println(s"Quotient: ${Rational.div(first, second)}")

  println("\n=== Normalization and large values ===")

  println(s"200 / 400 is normalized to ${Rational(200, 400)}")

  val large = Rational(BigInt("9999999999999999999999"), BigInt(1))
  println(s"Large exact square: ${Rational.times(large, large)}")

  println("\n=== Parsing and ordering ===")

  val parsed = " -12 / 18 ".toRational
  println(s"Parsed and normalized: $parsed")
  println(s"Sorted values: ${List(first, second, parsed).sorted}")
}
