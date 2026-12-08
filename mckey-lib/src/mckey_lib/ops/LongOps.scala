package mckey_lib.ops

import scala.annotation.{tailrec, targetName}

object LongOps:
  extension (self: Long)    
    @targetName("posModInt")
    inline def %%(mod: Int): Int = (self %% mod.toLong).toInt

    @targetName("posMod")
    inline def %%(mod: Long): Long =
      require(mod > 0, s"Positive modulo requires a positive modulus, got $mod")
      Math.floorMod(self, mod)

    @targetName("geLt")
    inline def >=<(n: Long): Boolean = self >= 0 && self < n

    @targetName("geLt")
    inline def >=<[A: Numeric as N](t: (A, A)): Boolean = self >= N.toLong(t._1) && self < N.toLong(t._2)

    @targetName("or")
    inline def ||(n: => Long): Long = if self != 0 then self else n

    @targetName("divMod")
    infix def /%(mod: Long): (Long, Long) = (self / mod, self % mod)

    @targetName("absDiff")
    inline def |-|(n: Long): Long = (self - n).abs

    @targetName("pow")
    def **(n: Int): Long =
      require(n >= 0, s"Integer exponent must be non-negative, got $n")

      @tailrec
      def loop(base: Long, exponent: Int, result: Long): Long =
        if exponent == 0 then result
        else
          val nextResult =
            if (exponent & 1) == 1 then Math.multiplyExact(result, base)
            else result
          if exponent == 1 then nextResult
          else loop(Math.multiplyExact(base, base), exponent >>> 1, nextResult)

      loop(self, n, 1L)

    def triangular: Long = (self + 1) * self / 2
    def triangularRoot: Long = ((Math.sqrt(8D * self + 1) - 1) / 2).floor.toLong

    inline def digits: Int =
      if self < 0 then self.toString.length - 1 else self.toString.length

    @tailrec
    infix def gcd(y: Long): Long = if y == 0 then self.abs else y.gcd(self % y)
    infix def lcm(y: Long): Long =
      if self == 0 || y == 0 then 0L
      else (self / (self gcd y) * y).abs

    /** multiplicative inverse mod N, toth euler .. see also BigInt */
    def modInv(mod: Long): Long =
      @tailrec
      def loop(a: Long, b: Long, x0: Long, x1: Long): Long =
        if a > 1 then loop(b, a % b, x1 - a / b * x0, x0)
        else if x1 < 0 then x1 + mod
        else x1
      loop(self, mod, 0, 1)

    def big: BigInt = BigInt(self)
