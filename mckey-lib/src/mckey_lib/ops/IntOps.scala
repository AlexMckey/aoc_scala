package mckey_lib.ops

import scala.annotation.{tailrec, targetName}
import scala.util.Try

object IntOps:

  extension (self: Int)
    @targetName("posMod")
    inline def %%(mod: Int): Int =
      require(mod > 0, s"Positive modulo requires a positive modulus, got $mod")
      Math.floorMod(self, mod)

    @targetName("geLt")
    inline def >=<(n: Int): Boolean = self >= 0 && self < n

    @targetName("geLt")
    inline def >=<[A: Numeric as N](t: (A, A)): Boolean = self >= N.toLong(t._1) && self < N.toLong(t._2)

    @targetName("or")
    inline def ||(n: => Int): Int = if self != 0 then self else n

    @targetName("ceilDiv")
    inline def /^(n: Int): Int =
      require(n > 0, s"Ceiling division requires a positive divisor, got $n")
      val quotient = Math.floorDiv(self, n)
      if Math.floorMod(self, n) == 0 then quotient else Math.addExact(quotient, 1)

    infix def divMod(mod: Int): (Int, Int) = (self / mod, self % mod)

    inline def odd: Boolean = self % 2 != 0

    inline def even: Boolean = self % 2 == 0

    infix def mid(n: Int): Int = (self + n) / 2

    @tailrec infix def gcd(y: Int): Int =
      if y == 0 then self.abs else y.gcd(self % y)

    infix def lcm(y: Int): Int =
      if self == 0 || y == 0 then 0
      else (self / (self gcd y) * y).abs

    def big: BigInt = BigInt(self)

    @targetName("mulLong")
    def *<(o: Int): Long = self.toLong * o
    @targetName("plusLong")
    def +<(o: Int): Long = self.toLong + o
    @targetName("minusLong")
    def -<(o: Int): Long = self.toLong - o

    @targetName("plusMod")
    def +%(o: Int)(using M: IntMod): Int  = (self + o)  % M
    @targetName("plusPosMod")
    def +%%(o: Int)(using M: IntMod): Int = (self + o) %% M
    @targetName("minusMod")
    def -%(o: Int)(using M: IntMod): Int  = (self - o)  % M
    @targetName("minusPosMod")
    def -%%(o: Int)(using M: IntMod): Int = (self - o) %% M

  inline def posMod(a: Int, b: Int): Int = a %% b

  extension (self: BigInt.type)
    def unapply(s: String): Option[BigInt] = Try(BigInt(s)).toOption

  opaque type IntMod = Int

  object IntMod:
    def apply(i: Int): IntMod = i
