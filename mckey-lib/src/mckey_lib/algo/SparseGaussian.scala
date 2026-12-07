package mckey_lib.algo

import mckey_lib.rational.Rational

import scala.collection.immutable.ListMap
import scala.math.Fractional.Implicits.infixFractionalOps

/** Sparse Gauss–Jordan elimination over [[Rational]].
  *
  * `solve` returns `None` when the equations contradict each other.
  * `Solution.fixed` is the unique value of one variable. A determined value may
  * be fractional; a variable that still depends on a free one is not fixed.
  *
  * [[DenseGaussian]] is the dense solver over an integral type. Its `fixed`
  * additionally requires the value to be integral.
  */
object SparseGaussian:

  final case class Equation[V](coefficients: Map[V, Rational], constant: Rational):
    def *(k: Rational): Equation[V] =
      if isZero(k) then Equation(Map.empty, Rational(0))
      else
        val scaled = coefficients.foldLeft(Map.empty[V, Rational]):
          case (acc, (variable, coefficient)) =>
            val next = coefficient * k
            if isZero(next) then acc else acc.updated(variable, next)
        Equation(scaled, constant * k)

    def -(other: Equation[V]): Equation[V] =
      val diff = (coefficients.keySet ++ other.coefficients.keySet).foldLeft(Map.empty[V, Rational]):
        (acc, variable) =>
          val coefficient = coefficients.getOrElse(variable, zero) - other.coefficients.getOrElse(variable, zero)
          if isZero(coefficient) then acc else acc.updated(variable, coefficient)
      Equation(diff, constant - other.constant)

    /** Remove `variable` using a pivot equation whose coefficient of it is 1. */
    def eliminate(variable: V, pivot: Equation[V]): Equation[V] =
      coefficients.get(variable).fold(this)(coefficient => this - pivot * coefficient)

  object Equation:
    def apply[V](constant: Int)(terms: (V, Int)*): Equation[V] =
      val coefficients = terms.groupMapReduce(_._1)(term => Rational(term._2))(_ + _)
      Equation(coefficients.filterNot((_, coefficient) => isZero(coefficient)), Rational(constant))

  /** Solved system. `dependent` variables have a pivot row. `free` variables do not.
    * `fixed` is a dependent variable whose row no longer mentions a free one.
    */
  final class Solution[V] private[algo] (private val rows: ListMap[V, Equation[V]]):
    val dependent: IndexedSeq[V] = rows.keys.toIndexedSeq

    val free: IndexedSeq[V] =
      val pivot = rows.keySet
      rows.valuesIterator.flatMap(_.coefficients.keysIterator).filterNot(pivot.contains).distinct.toIndexedSeq

    def rank: Int = dependent.length

    def fixed(variable: V): Option[Rational] =
      rows.get(variable).filter(isSingleton(_, variable)).map(_.constant)

    private def isSingleton(equation: Equation[V], variable: V): Boolean =
      equation.coefficients.sizeIs == 1 && equation.coefficients.contains(variable)

    override def toString: String =
      s"Solution(rank=$rank, dependent=$dependent, free=$free)"

  def solve[V](equations: Iterable[Equation[V]]): Option[Solution[V]] =
    val rows = equations.foldLeft(Option(ListMap.empty[V, Equation[V]])):
      case (Some(rows), equation) => add(rows, equation)
      case (none, _) => none
    rows.map(Solution(_))

  private val zero = Rational(0)

  private def isZero(value: Rational): Boolean = value.numerator == 0

  private def add[V](rows: ListMap[V, Equation[V]], equation: Equation[V]): Option[ListMap[V, Equation[V]]] =
    val reduced = rows.foldLeft(equation)((current, entry) => current.eliminate(entry._1, entry._2))
    choosePivot(reduced.coefficients, rows) match
      case None =>
        if isZero(reduced.constant) then Some(rows) else None
      case Some((variable, coefficient)) =>
        val pivot = reduced * (Rational(1) / coefficient)
        val cleared = rows.map((name, row) => name -> row.eliminate(variable, pivot))
        Some(cleared.updated(variable, pivot))

  /** Fewest existing rows first, then the shortest coefficient, then a stable name. */
  private def choosePivot[V](coefficients: Map[V, Rational], rows: ListMap[V, Equation[V]]): Option[(V, Rational)] =
    val uses = coefficients.keysIterator.map { variable =>
      variable -> rows.count((_, equation) => equation.coefficients.contains(variable))
    }.toMap
    coefficients.foldLeft(Option.empty[(V, Rational)]):
      case (best, (variable, coefficient)) =>
        if isZero(coefficient) then best
        else
          best match
            case Some(current) if !prefer(variable, coefficient, current, uses) => best
            case _ => Some(variable -> coefficient)

  private def prefer[V](
      variable: V,
      coefficient: Rational,
      current: (V, Rational),
      uses: Map[V, Int],
  ): Boolean =
    val (currentVariable, currentCoefficient) = current
    val byUse = uses(variable).compare(uses(currentVariable))
    if byUse != 0 then byUse < 0
    else
      val byWeight = weight(coefficient).compare(weight(currentCoefficient))
      if byWeight != 0 then byWeight < 0
      else
        val byName = variable.toString.compareTo(currentVariable.toString)
        if byName != 0 then byName < 0 else variable.hashCode < currentVariable.hashCode

  private def weight(value: Rational): Int =
    value.numerator.abs.bitLength + value.denominator.bitLength
