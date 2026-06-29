package mckey_lib.ops

import mckey_lib.Pair

import scala.annotation.tailrec
import scala.math.Integral.Implicits.infixIntegralOps

object IntegralOps:
  extension [N: Integral](a: Pair[N])
    infix def cross(b: Pair[N]): N = a(0) * b(1) - b(0) * a(1)

  extension [N: Integral as I](n: N)
    def shoelace(points: Vector[Pair[N]]): N =
      I.abs(points.indices.map { i =>
        val next = if i == (points.size - 1) then 0 else i + 1
        points(i) cross points(next)
      }.sum / I.fromInt(2))

    /** Pick's theorem: Find total area of a polygon, including the perimeter,
     * given number of interior points and points on the boundary */
    def picks(interior: N, boundary: N): N =
      interior + boundary / I.fromInt(2) - I.one

    def lcm(list: Iterable[N]): N =
      list.foldLeft(I.one)(lcm)

    def lcm(a: N, b: N): N =
      if a == I.zero || b == I.zero then I.zero
      else I.abs(a / gcd(a, b) * b) // divide before multiply to reduce overflow risk

    @tailrec
    def gcd(x: N, y: N): N =
      if y == I.zero then I.abs(x) else gcd(y, x % y)

//  def extendedGcd[A](a: A, b: A)(using aIntegral: Integral[A]): ((A, A), A, (A, A)) =
//
//    @tailrec
//    def helper(s: A, oldS: A, t: A, oldT: A, r: A, oldR: A): ((A, A), A, (A, A)) =
//      if r == 0 then
//        ((oldS, oldT), oldR, (s, t))
//      else
//        val q = oldR / r
//        helper(oldS - q * s, s, oldT - q * t, t, oldR - q * r, r)
//
//    helper(aIntegral.zero, aIntegral.one, aIntegral.one, aIntegral.zero, b, a)
//
//  def gcd[A: Integral](a: A, b: A): A = extendedGcd(a, b)._2
//
//  def gcd[A: Integral](as: Seq[A]): A = as.reduce(gcd(_, _))
//
//  def lcm[A: Integral](a: A, b: A): A =
//    a / gcd(a, b) * b // divide before multiply to reduce overflow risk
//
//  def lcm[A: Integral](as: Seq[A]): A = as.reduce(lcm(_, _))
