import mckey_lib.modulus.*

val bigModExamples = {
  given modulus: BigMod = BigMod(11)

  val a: BigMod = BigMod(8)
  val b: BigMod = BigMod(7)

  println("=== Modular arithmetic with an explicit modulus ===")
  println(s"8 + 7 mod 11: ${(a + b).toIndex}")
  println(s"8 - 20 mod 11: ${(a - 20L).toIndex}")
  println(s"8 * 7 mod 11: ${(a * b).toIndex}")
  println(s"8^5 mod 11: ${(a ** 5L).toIndex}")
  println(s"Inverse of 7 mod 11: ${b.modInv.toIndex}")
  println(s"7 * inverse(7) mod 11: ${(b * b.modInv).toIndex}")
  println(s"Negative representative normalized to index: ${(-a).toIndex}")

  println("\n=== Logarithmic geometric sums ===")

  val coefficient: BigMod = BigMod(3)
  val ratio: BigMod = BigMod(2)
  val terms = 10L
  val fast = coefficient.geometricSum(ratio, terms).toIndex
  val direct =
    (0L until terms)
      .foldLeft(BigMod.zero)((sum, exponent) => sum + coefficient * (ratio ** exponent))
      .toIndex

  println(s"3 * (1 + 2 + ... + 2^9) mod 11: $fast")
  println(s"Direct computation agrees: ${fast == direct}")
  println(s"Zero terms: ${coefficient.geometricSum(ratio, 0).toIndex}")
}
