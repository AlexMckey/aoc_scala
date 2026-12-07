package mckey_lib.algo

import com.microsoft.z3.{ArithExpr, Context, RatNum, RealExpr, RealSort, Status}

import java.math.BigInteger
import scala.jdk.CollectionConverters.*

/** Real arithmetic in Z3. The session opens a context, solves, and closes it.
  *
  * Equations may be fractional. `uniqueInt` and `uniqueInts` return a value only
  * when it is an integer and no other assignment satisfies the same equations.
  */
object Z3Solver:

  def reals[A](body: RealSession ?=> A): A =
    val ctx = new Context(Map("model" -> "true").asJava)
    try
      given RealSession = RealSession(ctx)
      body(using summon[RealSession])
    finally ctx.close()

  def real(name: String)(using session: RealSession): RealExpr =
    session.variable(name)

  def int(value: Int)(using session: RealSession): RatNum =
    session.literal(value)

  def uniqueInt(expr: RealExpr)(using RealSession): Option[Int] =
    uniqueInts(Seq(expr)).map(_.head)

  def uniqueInts(exprs: Seq[RealExpr])(using session: RealSession): Option[Seq[Int]] =
    session.uniqueInts(exprs)

  extension (lhs: ArithExpr[RealSort])(using session: RealSession)
    infix def ===(rhs: ArithExpr[RealSort]): Unit = session.equate(lhs, rhs)
    infix def +(rhs: ArithExpr[RealSort]): ArithExpr[RealSort] = session.plus(lhs, rhs)
    infix def *(factor: Int): ArithExpr[RealSort] = session.times(lhs, factor)

final class RealSession private[algo] (private val ctx: Context):
  private val solver = ctx.mkSolver()

  private[algo] def variable(name: String): RealExpr = ctx.mkRealConst(name)

  private[algo] def literal(value: Int): RatNum = ctx.mkReal(value)

  private[algo] def equate(lhs: ArithExpr[RealSort], rhs: ArithExpr[RealSort]): Unit =
    solver.add(ctx.mkEq(lhs, rhs))

  private[algo] def plus(lhs: ArithExpr[RealSort], rhs: ArithExpr[RealSort]): ArithExpr[RealSort] =
    ctx.mkAdd(lhs, rhs)

  private[algo] def times(lhs: ArithExpr[RealSort], factor: Int): ArithExpr[RealSort] =
    ctx.mkMul(lhs, ctx.mkReal(factor))

  private[algo] def uniqueInts(exprs: Seq[RealExpr]): Option[Seq[Int]] =
    if solver.check() != Status.SATISFIABLE then None
    else if exprs.isEmpty then Some(Seq.empty)
    else
      val model = solver.getModel
      val values = exprs.map(asInt(model, _))
      if values.exists(_.isEmpty) then None
      else
        val ints = values.flatten
        solver.push()
        val pinned = exprs.zip(ints).map((expr, value) => ctx.mkEq(expr, ctx.mkReal(value)))
        solver.add(ctx.mkNot(ctx.mkAnd(pinned.toArray*)))
        val unique = solver.check() == Status.UNSATISFIABLE
        solver.pop()
        if unique then Some(ints) else None

  private def asInt(model: com.microsoft.z3.Model, expr: RealExpr): Option[Int] =
    val value = model.eval(expr, true)
    if !value.isRatNum then None
    else
      val rat = value.asInstanceOf[RatNum]
      val numerator = rat.getNumerator.getBigInteger
      if rat.getDenominator.getBigInteger != BigInteger.ONE then None
      else if numerator.compareTo(BigInteger.valueOf(Int.MinValue)) < 0 then None
      else if numerator.compareTo(BigInteger.valueOf(Int.MaxValue)) > 0 then None
      else Some(numerator.intValue)
