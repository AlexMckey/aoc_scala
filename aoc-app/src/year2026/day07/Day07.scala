package year2026.day07

import mckey_lib.geometry.grid.Pos
import mckey_lib.algo.DenseGaussian
import mckey_lib.aoc.*
import mckey_lib.syntax.*
import mckey_lib.parser.{Parse, Word}
import year2026.Year2026Day

import scala.collection.mutable

type Loc = String
type Input = List[Location]
given Parse[String] = summon[Parse[Word]].map(_.value)

enum Location derives Parse:
  @fmt("{l} is at {p}")
  case At(l: Loc, p: Pos)
  @fmt("{l} is {d} from {from}")
  case Offset(l: Loc, d: Pos, from: Loc)
  @fmt("{l} is between {l1} and {l2}")
  case Between(l: Loc, l1: Loc, l2: Loc)

object Day07 extends Year2026Day[Input](7, "Lava Flows"):

  import Location.*

  private def findShovel(locations: Input): Option[Pos] =
    val bug: mutable.Map[Loc, Pos] = mutable.Map()
    val ats = locations.collect { case At(l, p) => l -> p }
    bug.addAll(ats.toMap)
    while !bug.contains("SHOVEL") do
      val add = locations.collect {
        case Offset(l, d, f) if bug.contains(f) => l -> (bug(f) + d)
        case Between(l, l1, l2) if bug.contains(l1) && bug.contains(l2) => l -> (bug(l1) + bug(l2)) / 2
      }
      if add.isEmpty then return None else bug.addAll(add)
    end while
    bug.get("SHOVEL")

  override def part1(data: Input): EResult =
    findShovel(data).map(p => s"${p.x},${p.y}")
      .toRight(AOCError.RuntimeError("SHOVEL not found"))

  private val Barrel = "X"

  private def containsBarrel(locations: Input): Boolean =
    locations.exists:
      case At(l, _) => l == Barrel
      case Offset(l, _, from) => l == Barrel || from == Barrel
      case Between(l, l1, l2) => l == Barrel || l1 == Barrel || l2 == Barrel

  private def locationIndex(locations: Input): Map[Loc, Int] =
    locations.flatMap:
      case At(l, _) => Seq(l)
      case Offset(l, _, from) => Seq(l, from)
      case Between(l, l1, l2) => Seq(l, l1, l2)
    .toSet.toSeq.zipWithIndex.toMap

  /** One coordinate axis. Each instruction contributes a single sparse row. */
  private def solveAxis(locations: Input, indexOf: Map[Loc, Int], coord: Pos => Int): Option[Int] =
    val width = indexOf.size
    val rows = Array.ofDim[Int](locations.size, width)
    val rhs = new Array[Int](locations.size)
    locations.zipWithIndex.foreach: (location, row) =>
      location match
        case At(l, pos) =>
          rows(row)(indexOf(l)) = 1
          rhs(row) = coord(pos)
        case Offset(l, offset, from) =>
          rows(row)(indexOf(l)) += 1
          rows(row)(indexOf(from)) -= 1
          rhs(row) = coord(offset)
        case Between(l, l1, l2) =>
          rows(row)(indexOf(l)) += 2
          rows(row)(indexOf(l1)) -= 1
          rows(row)(indexOf(l2)) -= 1
    DenseGaussian.solve(rows.map(_.toIndexedSeq).toIndexedSeq, rhs.toIndexedSeq)
      .flatMap(_.fixed(indexOf(Barrel)))

  def findBarrel(locations: Input): Option[Pos] =
    val indexOf = locationIndex(locations)
    for
      x <- solveAxis(locations, indexOf, _.x)
      y <- solveAxis(locations, indexOf, _.y)
    yield Pos(x, y)

  override def part2(data: Input): EResult =
    if !containsBarrel(data) then Left(AOCError.Unsolved("no barrel in this input"))
    else
      findBarrel(data)
        .map(p => s"${p.x},${p.y}")
        .toRight(AOCError.RuntimeError("BARREL not found"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B",
      Some("10185,13797") -> None,
    ),
  )

  override val expected: ExpectedResult = Some("10364,15127") -> Some("17387,11625")

@main def run(): Unit = Day07.runStandalone

//Year 2026 Day 07: Lava Flows
//   === TEST: Test1 ===
// [V] Part 1: 10185,13797
// [?] Part 2: no barrel in this input
//
//=== Running on Real Data ===
//Year 2026 Day 07: Lava Flows
//     Parse : [ 27.8ms |    3,17MB ]
// [V] Part 1: [ 7.93ms |  317,52KB ] -> 10364,15127
// [V] Part 2: [ 320.ms |   71,39MB ] -> 17387,11625
