package mckey_lib.search

import scala.annotation.tailrec
import scala.math.Integral.Implicits.infixIntegralOps

object BinarySearch:
  /** Binary search for the threshold of a monotonic predicate.
   * Finds the first `n` where `p(result(n)) == true`, assuming `start` is
   * false and `end` is true.
   */
  def binarySearch[A, N](start: N, end: N)(result: N => A)(p: A => Boolean)
                        (using n: Integral[N], ce: CanEqual[N, N]): (N, A) =
    val two = n.fromInt(2)

    require(!p(result(start)), s"Invariant failed: p(start) must be false, but it was true for $start")
    require(p(result(end)), s"Invariant failed: p(end) must be true, but it was false for $end")

    @tailrec
    def rec(low: N, high: N): (N, A) =
      if low == high then
        (low, result(low))
      else
        val mid = low + (high - low) / two
        val midRes = result(mid)

        if p(midRes) then rec(low, mid)
        else rec(mid + n.one, high)

    rec(start, end)
