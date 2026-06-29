package mckey_lib.modulus

import scala.annotation.tailrec
import mckey_lib.ops.IntOps.unapply

opaque type BigMod = BigInt

private def positiveModulus(M: BigMod): BigInt =
  require(M > 0, s"Modulus must be positive: $M")
  M

extension (self: BigMod)
  /** This as a positive integer value. */
  def toIndex(using M: BigMod): Int          = self.mod(positiveModulus(M)).toInt
  def toLong: Long                           = self.toLong
  def +(o: Long)(using M: BigMod): BigMod    = (self + o).mod(positiveModulus(M))
  def -(o: Long)(using M: BigMod): BigMod    = (self - o).mod(positiveModulus(M))
  def *(o: Long)(using M: BigMod): BigMod    = (self * o).mod(positiveModulus(M))
  def **(o: Long)(using M: BigMod): BigMod   = self.modPow(o, positiveModulus(M))
  def +(o: BigMod)(using M: BigMod): BigMod  = (self + o).mod(positiveModulus(M))
  def -(o: BigMod)(using M: BigMod): BigMod  = (self - o).mod(positiveModulus(M))
  def *(o: BigMod)(using M: BigMod): BigMod  = (self * o).mod(positiveModulus(M))
  def **(o: BigInt)(using M: BigMod): BigMod = self.modPow(o, positiveModulus(M))
  def modInv(using M: BigMod): BigMod        = self.modInverse(positiveModulus(M))
  def unary_- : BigMod                       = -self

  /** `self * (1 + b + b^2 + ... + b^(n - 1))`. Runs in O(log(n)). */
  def geometricSum(b: BigMod, n: Long)(using M: BigMod): BigMod =
    require(n >= 0, s"Term count must be non-negative: $n")
    val mod = positiveModulus(M)
    @tailrec def loop(t: BigInt, e: BigInt, n: Long, total: BigInt): BigInt =
      if n == 0 then (self * total).mod(mod)
      else
        val nextTotal = if n % 2 == 1 then (total * e + t).mod(mod) else total
        loop((t * (e + 1)).mod(mod), (e * e).mod(mod), n / 2, nextTotal)
    loop(BigMod.one, b, n, BigMod.zero)

object BigMod:
  val zero: BigMod                       = BigInt(0)
  val one: BigMod                        = BigInt(1)
  def apply(l: Long): BigMod             = BigInt(l)
  def unapply(s: String): Option[BigMod] = BigInt.unapply(s)
