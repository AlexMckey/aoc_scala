package mckey_lib.algo

import scala.annotation.tailrec
import scala.collection.mutable
import scala.math.Integral.Implicits.infixIntegralOps
import scala.math.Ordered.orderingToOrdered
import scala.reflect.ClassTag

/** Exact dense solution of a linear system over an integral type.
  *
  * [[SparseGaussian]] is the sparse exact solver over rational numbers.
  *
  * `solve` returns `None` when the equations have no rational solution.
  * A solution can still refuse an assignment: `evaluate` and `fixed` return
  * `None` when a dependent variable would not be an integer. Intermediate
  * products have to fit in `A`.
  */
object DenseGaussian:

  /** Solved system. `dependent` variables have a pivot row. `free` variables do not.
    *
    * `evaluate` takes one value per free variable, in that same order, and returns
    * every variable in the original column order. `fixed` is a dependent variable
    * whose row no longer mentions a free one, when that value is integral.
    */
  final class Solution[A] private[algo] (
      val dependent: IndexedSeq[Int],
      val free: IndexedSeq[Int],
      private val pivot: Array[A],
      private val constant: Array[A],
      private val freeCoefficient: Array[Array[A]],
      private val equationOf: Array[Int],
  )(using integral: Integral[A]):
    private val zero = integral.zero

    val variables: Int = equationOf.length

    def rank: Int = dependent.length

    def fixed(variable: Int): Option[A] =
      require(variable >= 0 && variable < variables, s"Variable $variable is outside 0 until $variables")
      val equation = equationOf(variable)
      if equation < 0 then None
      else
        var freeIndex = 0
        var determined = true
        while freeIndex < free.length && determined do
          if freeCoefficient(equation)(freeIndex) != zero then determined = false
          freeIndex += 1
        if determined then divideExact(constant(equation), pivot(equation)) else None

    def evaluate(freeValues: Seq[A]): Option[IndexedSeq[A]] =
      require(freeValues.size == free.length, s"Expected ${free.length} free values, got ${freeValues.size}")
      val values = mutable.ArrayBuffer.fill(variables)(zero)
      var freeIndex = 0
      while freeIndex < free.length do
        values(free(freeIndex)) = freeValues(freeIndex)
        freeIndex += 1

      var equation = 0
      var solved = true
      while equation < dependent.length && solved do
        var remainder = constant(equation)
        var index = 0
        while index < free.length do
          remainder = remainder - freeCoefficient(equation)(index) * freeValues(index)
          index += 1
        divideExact(remainder, pivot(equation)) match
          case Some(value) => values(dependent(equation)) = value
          case None => solved = false
        equation += 1
      if solved then Some(values.toIndexedSeq) else None

    /** Assignment with every free variable set to zero, when that is integral. */
    def particular: Option[IndexedSeq[A]] =
      evaluate(Seq.fill(free.length)(zero))

    private def divideExact(numerator: A, denominator: A): Option[A] =
      if numerator % denominator == zero then Some(numerator / denominator) else None

    override def toString: String =
      s"Solution(rank=$rank, dependent=$dependent, free=$free)"

  def solve[A: ClassTag](coefficients: Seq[Seq[A]], constants: Seq[A])(using integral: Integral[A]): Option[Solution[A]] =
    val m = coefficients.size
    val n = if m == 0 then 0 else coefficients.head.size
    require(constants.size == m, s"Expected $m constants, got ${constants.size}")
    require(coefficients.forall(_.size == n), s"Expected every equation to have $n coefficients")

    val rows = Array.tabulate(m, n)((equation, variable) => coefficients(equation)(variable))
    val constant = Array.tabulate(m)(equation => constants(equation))
    val zero = integral.zero
    val one = integral.one

    def gcd(left: A, right: A): A =
      @tailrec def loop(x: A, y: A): A =
        if y == zero then integral.abs(x) else loop(y, x % y)
      loop(left, right)

    def swap(left: Int, right: Int): Unit =
      if left != right then
        val row = rows(left)
        rows(left) = rows(right)
        rows(right) = row
        val value = constant(left)
        constant(left) = constant(right)
        constant(right) = value

    def negate(row: Int): Unit =
      var col = 0
      while col < n do
        rows(row)(col) = -rows(row)(col)
        col += 1
      constant(row) = -constant(row)

    def normalize(row: Int): Unit =
      var divisor = constant(row)
      var col = 0
      while col < n do
        divisor = gcd(divisor, rows(row)(col))
        col += 1
      if divisor > one then
        col = 0
        while col < n do
          rows(row)(col) = rows(row)(col) / divisor
          col += 1
        constant(row) = constant(row) / divisor

    /** Clears column `col` in `dst` using the pivot row `src`.
      *
      * The pivot row is zero to the left of its pivot, so those columns of
      * `dst` are only scaled. Both factors come from `gcd`, and the column
      * becomes zero without leaving the integers.
      */
    def eliminate(col: Int, src: Int, dst: Int): Unit =
      val below = rows(dst)(col)
      if below != zero then
        val pivotValue = rows(src)(col)
        val divisor = gcd(pivotValue, below)
        val srcFactor = -below / divisor
        val dstFactor = pivotValue / divisor
        var j = 0
        while j < col do
          rows(dst)(j) = dstFactor * rows(dst)(j)
          j += 1
        while j < n do
          rows(dst)(j) = dstFactor * rows(dst)(j) + srcFactor * rows(src)(j)
          j += 1
        constant(dst) = dstFactor * constant(dst) + srcFactor * constant(src)
        normalize(dst)

    def findPivot(col: Int, from: Int): Int =
      var best = -1
      var bestAbs = zero
      var row = from
      while row < m do
        val value = rows(row)(col)
        if value != zero then
          val magnitude = integral.abs(value)
          if best < 0 || magnitude < bestAbs then
            best = row
            bestAbs = magnitude
        row += 1
      best

    var rank = 0
    var col = 0
    while col < n do
      val pivotRow = findPivot(col, rank)
      if pivotRow >= 0 then
        swap(rank, pivotRow)
        normalize(rank)
        if rows(rank)(col) < zero then negate(rank)
        var below = rank + 1
        while below < m do
          eliminate(col, rank, below)
          below += 1
        rank += 1
      col += 1

    var tail = rank
    while tail < m do
      if constant(tail) != zero then return None
      tail += 1

    val dependent = mutable.ArrayBuffer.empty[Int]
    val free = mutable.ArrayBuffer.empty[Int]
    var equation = 0
    col = 0
    while col < n do
      if equation >= rank || rows(equation)(col) == zero then free += col
      else
        dependent += col
        var above = 0
        while above < equation do
          eliminate(col, equation, above)
          above += 1
        equation += 1
      col += 1

    val dependentCols = dependent.toIndexedSeq
    val freeCols = free.toIndexedSeq
    val pivot = Array.tabulate(dependentCols.length)(equation => rows(equation)(dependentCols(equation)))
    val solvedConstant = Array.tabulate(dependentCols.length)(equation => constant(equation))
    val freeCoefficient = Array.tabulate(dependentCols.length, freeCols.length): (equationIndex, freeIndex) =>
      rows(equationIndex)(freeCols(freeIndex))
    val equationOf = Array.fill(n)(-1)
    var index = 0
    while index < dependentCols.length do
      equationOf(dependentCols(index)) = index
      index += 1

    Some(new Solution(dependentCols, freeCols, pivot, solvedConstant, freeCoefficient, equationOf))
