package year2026.day11

import mckey_lib.aoc.*
import mckey_lib.intervals.{Interval, IntervalSet}
import mckey_lib.syntax.*
import year2026.Year2026Day

enum Op derives Parse:
  @fmt("acc + {value}")
  case Add(value: Long)
  @fmt("{value} - acc")
  case Sub(value: Long)

  def apply(acc: Long): Long = this match
    case Add(v) => acc + v
    case Sub(v) => v - acc

  def apply(set: IntervalSet): IntervalSet = this match
    case Add(v) => set.shift(-v)
    case Sub(v) => set.reflect(v)

enum Rel derives Parse:
  @fmt("< {bound}")
  case LT(bound: Long)
  @fmt("> {bound}")
  case GT(bound: Long)

  def apply(acc: Long): Boolean = this match
    case LT(cond) => acc < cond
    case GT(cond) => acc > cond

enum Cmd derives Parse:
  @fmt("acc = {op} if acc {rel}")
  case When(op: Op, rel: Rel)
  @fmt("acc = {op}")
  case Run(op: Op)

  def apply(acc: Long): Long = this match
    case Run(op) => op(acc)
    case When(op, rel) => if rel(acc) then op(acc) else acc

  /** Values that this command sends into `targets`. The two branches sit on opposite sides of the bound. */
  def apply(targets: IntervalSet): IntervalSet = this match
    case Run(op) => op(targets)
    case When(op, Rel.LT(bound)) =>
      targets.atLeast(bound) ++ op(targets).below(bound)
    case When(op, Rel.GT(bound)) =>
      targets.atMost(bound) ++ op(targets).above(bound)

object Day11 extends Year2026Day[List[Cmd]](11, "Sprawling Warehouse"):

  private val targetID = 2026L
  private val targetLoc = IntervalSet.single(Interval.point(targetID))

  private def locationID(program: List[Cmd])(id: Long): Long =
    program.foldLeft(id)((acc, cmd) => cmd(acc))

  private def IDLocations(program: List[Cmd])(loc: IntervalSet): IntervalSet =
    program.foldRight(loc)((cmd, acc) => cmd(acc))

  override def part1(program: List[Cmd]): EResult =
    locationID(program)(targetID).toRight

  override def part2(program: List[Cmd]): EResult =
    IDLocations(program)(targetLoc).length.toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "acc = acc + 48 if acc < 460\nacc = 1538 - acc\nacc = 2109 - acc if acc > 1055\nacc = acc + 513\nacc = acc + -8 if acc > 1554\nacc = 3937 - acc\nacc = 4773 - acc if acc > 2385\nacc = acc + 1 if acc > 2380\nacc = 4765 - acc if acc < 2382\nacc = acc + -1 if acc < 2384\nacc = 4769 - acc if acc < 2385\nacc = acc + -359",
      Some(3545L) -> Some(40),
    ),
  )

  override val expected: ExpectedResult = Some(114416610143L) -> Some(192157933204408L)

@main def run(): Unit = Day11.runStandalone

//Year 2026 Day 11: Sprawling Warehouse
//   === TEST: Test1 ===
// [V] Part 1: 3545
// [V] Part 2: 40
//
//=== Running on Real Data ===
//Year 2026 Day 11: Sprawling Warehouse
//     Parse : [ 10.2ms |  974,23KB ]
// [V] Part 1: [ 0.78ms |  230,83KB ] -> 114416610143
// [V] Part 2: [ 242.ms |   63,82MB ] -> 192157933204408
