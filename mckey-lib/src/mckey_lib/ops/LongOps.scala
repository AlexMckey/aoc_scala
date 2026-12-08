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

    /** `k * (k + 1) / 2`. The even factor is divided out first, so the product fits whenever the result does. */
    def triangular: Long =
      require(self >= 0L, s"Triangular number is defined for non-negative values, got $self")
      if (self & 1L) == 0L then Math.multiplyExact(self >> 1, self + 1)
      else Math.multiplyExact(self, (self >>> 1) + 1L)

    /** Largest `k >= 0` such that `k.triangular <= self`.
      *
      * A `Double` square root rounds the wrong way just below large triangular
      * numbers, so the index is found by binary search over values whose
      * triangular number still fits in a `Long`.
      */
    def triangularRoot: Long =
      require(self >= 0L, s"Triangular root is defined for non-negative values, got $self")
      // T(4294967295) fits in a Long; T(4294967296) does not.
      val maxK = 4294967295L
      val hi0 = if self < maxK then self else maxK

      @tailrec
      def search(lo: Long, hi: Long): Long =
        if lo == hi then lo
        else
          val mid = lo + (hi - lo) / 2
          if (mid + 1).triangular <= self then search(mid + 1, hi)
          else search(lo, mid)

      search(0L, hi0)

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
