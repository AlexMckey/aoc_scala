import mckey_lib.aoc_sol.input.{Loader, defaultConfig}

val s = "acc = acc + 48 if acc < 460\nacc = 1538 - acc\nacc = 2109 - acc if acc > 1055\nacc = acc + 513\nacc = acc + -8 if acc > 1554\nacc = 3937 - acc\nacc = 4773 - acc if acc > 2385\nacc = acc + 1 if acc > 2380\nacc = 4765 - acc if acc < 2382\nacc = acc + -1 if acc < 2384\nacc = 4769 - acc if acc < 2385\nacc = acc + -359"
//val s = Loader(defaultConfig).loadData(2026,11).getOrElse("")

case class Span(lo: Long, hi: Long):
  def isEmpty: Boolean = lo > hi
  def contains(x: Long): Boolean = lo <= x && x <= hi
  def atMost(y: Long): Span = Span(lo, hi min y)
  def atLeast(y: Long): Span = Span(lo max y, hi)

object Span:
  val empty: Span = Span(1, 0)
  val infinity: Span = Span(-4_000_000_000_000_000_000L, 4_000_000_000_000_000_000L)

enum Condition:
  case Always
  case Less(cond: Long)
  case Greater(cond: Long)

  def apply(acc: Long): Boolean = this match
    case Always => true
    case Less(cond) => acc < cond
    case Greater(cond) => acc > cond

  def apply(span: Span): (Span, Span) = this match
    case Always => span -> Span.empty
    case Less(cond) => span.atMost(cond - 1) -> span.atLeast(cond)
    case Greater(cond) => span.atLeast(cond + 1) -> span.atMost(cond)

import Condition.*

object Cond:
  def of(s: String): Condition = s match
    case s" if acc < $cond" => Less(cond.toLong)
    case s" if acc > $cond" => Greater(cond.toLong)
    case _ => Always

enum Op:
  case Add(value: Long)
  case Sub(value: Long)

  def apply(acc: Long): Long = this match
    case Add(x) => acc + x
    case Sub(x) => x - acc

  def apply(span: Span): Span = this match
    case Add(x) => Span(span.lo + x, span.hi + x)
    case Sub(x) => Span(x - span.hi, x - span.lo)

import Op.*

case class Cmd(op: Op, cond: Condition):
  def apply(acc: Long): Long = if cond(acc) then op(acc) else acc

  def apply(span: Span): List[Span] =
    val (eval, skip) = cond(span)
    List(op(eval), skip).filterNot(_.isEmpty)

object Cmd:
  def of(s: String): Cmd = s match
    case s"acc = acc + $delta $rest" => Cmd(Add(delta.toLong), Cond.of(" " + rest))
    case s"acc = acc + $delta" => Cmd(Add(delta.toLong), Always)
    case s"acc = $delta - acc$rest" => Cmd(Sub(delta.toLong), Cond.of(rest))

val cmds = s.split("\n").map(Cmd.of)

cmds.foldLeft(2026L)((acc, cmd) => cmd(acc))

val cs = "412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447, 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507"
  .split(", ").map(_.toLong)

cs.map(n => cmds.foldLeft(n)((acc, cmd) => cmd(acc))).length

val sp0 = List(Span.infinity)
cmds(0)
val sp1 = sp0.flatMap(sp => cmds(0)(sp))
cmds(1)
val (eval, skip) = Always(Span(-3999999999999999952L,507))
List(Sub(1538)(eval), skip)
val sp2 = sp1.flatMap(sp => cmds(1)(sp))

val piecesBySpan: Map[Span, Long] =
  cmds.foldLeft(Map(Span.infinity -> 1L)): (acc, cmd) =>
    acc.toList
      .flatMap((span, pieces) => cmd(span).map(_ -> pieces))
      .groupMapReduce(_._1)(_._2)(_ + _)

piecesBySpan.collect{ case (span, pieces) if span.contains(2026) => pieces }.sum
