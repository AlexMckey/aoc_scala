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
    binarySearchFirstTrue(start, end)(result)(p)

  /** First index `n` in `[start, end]` such that `p(result(n))` is true.
    *
    * Requires `!p(result(start))` and `p(result(end))`.
    */
  def binarySearchFirstTrue[A, N](start: N, end: N)(result: N => A)(p: A => Boolean)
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

  /** Last index `n` in `[start, end]` such that `p(result(n))` is false.
    *
    * Requires `!p(result(start))` and `p(result(end))`. Equivalent to
    * `binarySearchFirstTrue(...)` with the index shifted by -1.
    */
  def binarySearchLastFalse[A, N](start: N, end: N)(result: N => A)(p: A => Boolean)
                                 (using n: Integral[N], ce: CanEqual[N, N]): (N, A) =
    val (firstTrue, _) = binarySearchFirstTrue(start, end)(result)(p)
    val lastFalse = firstTrue - n.one
    (lastFalse, result(lastFalse))

  /** Exponentially expands an upper bound until `p(result(hi))` becomes true.
    *
    * Starts from `start` (must be false) and doubles the step from `initialStep`
    * (default 1). Returns the first true index found during expansion (not necessarily
    * the minimal true — pair with [[binarySearchFirstTrue]] via [[binarySearchUnbounded]]).
    */
  def expandBound[A, N](start: N, initialStep: N)(result: N => A)(p: A => Boolean)
                      (using n: Integral[N], ce: CanEqual[N, N]): (N, A) =
    require(n.gt(initialStep, n.zero), s"initialStep must be positive, got $initialStep")
    require(!p(result(start)), s"Invariant failed: p(start) must be false, but it was true for $start")

    @tailrec
    def loop(hi: N, step: N): (N, A) =
      val value = result(hi)
      if p(value) then (hi, value)
      else
        val nextStep = n.times(step, n.fromInt(2))
        // Integral arithmetic may wrap; detect non-monotonic growth for positive steps.
        require(n.gt(nextStep, step), s"expandBound overflowed while searching from $start")
        val nextHi = hi + nextStep
        require(n.gt(nextHi, hi), s"expandBound overflowed while searching from $start")
        loop(nextHi, nextStep)

    val firstHi = start + initialStep
    require(n.gt(firstHi, start), s"expandBound overflowed while searching from $start")
    loop(firstHi, initialStep)

  def expandBound[A, N](start: N)(result: N => A)(p: A => Boolean)
                      (using n: Integral[N], ce: CanEqual[N, N]): (N, A) =
    expandBound(start, n.one)(result)(p)

  /** Finds the first true index without a known upper bound: expand, then binary search.
    *
    * Requires `!p(result(start))` and that a true value exists before overflow.
    */
  def binarySearchUnbounded[A, N](start: N)(result: N => A)(p: A => Boolean)
                                 (using n: Integral[N], ce: CanEqual[N, N]): (N, A) =
    val (hi, _) = expandBound(start)(result)(p)
    binarySearchFirstTrue(start, hi)(result)(p)
