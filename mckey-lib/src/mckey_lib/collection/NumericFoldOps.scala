package mckey_lib.collection

import mckey_lib.number.*
import mckey_lib.ops.LongOps.gcd

import scala.collection.IterableOnce
import scala.collection.parallel.ParIterable

extension [A](self: ParIterable[A])
  def sumMap[B: Numeric](f: A => B): B = self.map(f).sum
  def productMap[B: Numeric](f: A => B): B = self.map(f).product

extension [A](self: IterableOnce[A])

  def minMap[B: {Numeric as N, Extrema as X}](f: A => B): B =
    self.iterator.foldLeft(X.max)((minVal, a) => N.min(minVal, f(a)))

  def maxMap[B: {Numeric as N, Extrema as X}](f: A => B): B =
    self.iterator.foldLeft(X.min)((maxVal, a) => N.max(maxVal, f(a)))

  def sumMap[B: Numeric as N](f: A => B): B =
    self.iterator.foldLeft(N.zero)((acc, a) => N.plus(acc, f(a)))

  def productMap[B: Numeric as N](f: A => B): B =
    self.iterator.foldLeft(N.one)((acc, a) => N.times(acc, f(a)))

  /** Computes (min, max) in one iterator pass.
    * Avoids allocating intermediate Tuple2 values in the loop.
    */
  def rangeMap[B: {Numeric as N, Extrema as X}](f: A => B): (B, B) =
    val it = self.iterator
    if !it.hasNext then (X.max, X.min)
    else
      var minVal = X.max
      var maxVal = X.min
      while it.hasNext do
        val b = f(it.next())
        if N.lt(b, minVal) then minVal = b
        if N.gt(b, maxVal) then maxVal = b
      (minVal, maxVal)

  /** Computes the least common multiple for Long values. */
  def lcm(using L: A <:< Long): Long =
    val iterator = self.iterator
    var result = 1L
    var overflowed = false
    var zeroFound = false
    while iterator.hasNext && !zeroFound do
      val value = L(iterator.next())
      if value == 0 then zeroFound = true
      else if !overflowed then
        if value == Long.MinValue then overflowed = true
        else
          try result = Math.multiplyExact(result / result.gcd(value.abs), value.abs)
          catch case _: ArithmeticException => overflowed = true
    if zeroFound then 0L
    else if overflowed then throw new ArithmeticException("LCM exceeds Long range")
    else result
