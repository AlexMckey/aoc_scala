package mckey_lib.ops

import mckey_lib.Pair

import scala.annotation.tailrec
import scala.math.Integral.Implicits.infixIntegralOps

object IntegralOps:
  extension [N: Integral](a: Pair[N])
    infix def cross(b: Pair[N]): N = a(0) * b(1) - b(0) * a(1)

  extension [N: Integral as I](n: N)
    // /| returns both at once but calculates still separately...
    def /!(d: N): Option[N] = if n % d == 0 then Some(n / d) else None 
    
    /** Doubled area from Pick's theorem: `2 * interior + boundary - 2`. */
    def picks2(interior: N, boundary: N): N =
      I.fromInt(2) * interior + boundary - I.fromInt(2)

    /** Integer area from Pick's theorem. Requires an even doubled area.
      * For lattice polygons prefer [[mckey_lib.geometry.grid.Pos.picks]].
      */
    def picks(interior: N, boundary: N): N =
      val doubledArea = n.picks2(interior, boundary)
      require(doubledArea % I.fromInt(2) == I.zero, s"Pick's theorem gives a non-integer area: $doubledArea/2")
      doubledArea / I.fromInt(2)

//    def lcm(list: Iterable[N]): N =
//      list.foldLeft(I.one)(lcm)
//
//    def lcm(a: N, b: N): N =
//      if a == I.zero || b == I.zero then I.zero
//      else I.abs(a / gcd(a, b) * b) // divide before multiply to reduce overflow risk
//
//    @tailrec
//    def gcd(x: N, y: N): N =
//      if y == I.zero then I.abs(x) else gcd(y, x % y)

  /** Returns `(x, y, g)` such that `a*x + b*y = g = gcd(|a|, |b|)` (signs follow inputs). */
  def extendedGcd[N: Integral as I](a: N, b: N): (N, N, N) =
    @tailrec
    def loop(r: N, oldR: N, s: N, oldS: N, t: N, oldT: N): (N, N, N) =
      if r == I.zero then (oldS, oldT, oldR)
      else
        val q = oldR / r
        loop(oldR - q * r, r, oldS - q * s, s, oldT - q * t, t)

    val (x, y, g) = loop(b, a, I.zero, I.one, I.one, I.zero)
    (x, y, I.abs(g))
  
  def gcd[A: Integral](a: A, b: A): A = extendedGcd(a, b)._3

  def gcd[A: Integral](as: Iterable[A]): A = as.reduce(gcd(_, _))

  def lcm[A: Integral as I](a: A, b: A): A =
    val divisor = gcd(a, b)
    if divisor == I.zero then I.zero
    else I.abs(a / divisor * b) // divide before multiply to reduce overflow risk

  def lcm[A: Integral](as: Iterable[A]): A = as.reduce(lcm(_, _))

  /** Chinese Remainder Theorem for congruences `x ≡ remainders(i) (mod moduli(i))`.
    *
    * Moduli need not be pairwise coprime; returns `None` when inconsistent.
    * Result is in `0 until lcm(moduli)` when a solution exists.
    * All intermediate arithmetic must fit in `Long`; otherwise this method
    * throws [[ArithmeticException]].
    */
  def chineseRemainder(congruences: Seq[(Long, Long)]): Option[Long] =
    if congruences.isEmpty then Some(0L)
    else
      congruences.foldLeft(Option(0L -> 1L)):
        case (None, _) => None
        case (Some((accRem, accMod)), (rem, mod)) =>
          require(mod > 0, s"Modulus must be positive, got $mod")
          val a = Math.floorMod(rem, mod)
          val (s, _, g) = extendedGcd(accMod, mod)
          val difference = Math.subtractExact(a, accRem)
          if difference % g != 0 then None
          else
            val mod1 = accMod / g
            val mod2 = mod / g
            val diff = difference / g
            val inv = Math.floorMod(s, mod2)
            val k = Math.floorMod(Math.multiplyExact(diff, inv), mod2)
            val newMod = Math.multiplyExact(mod1, mod)
            val newRem = Math.floorMod(Math.addExact(accRem, Math.multiplyExact(accMod, k)), newMod)
            Some(newRem -> newMod)
      .map(_._1)
