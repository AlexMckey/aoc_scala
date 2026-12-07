import mckey_lib.aoc_sol.input.{Loader, defaultConfig}
import mckey_lib.algo.DenseGaussian
import mckey_lib.geometry.grid.Pos
import mckey_lib.parser.{Parse, Word, fmt}

import scala.collection.mutable

type Label = String
given Parse[String] = summon[Parse[Word]].map(_.value)

//val s = "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"
val s = Loader(defaultConfig).loadData(2026,7).getOrElse("")

enum ShovelLoc derives Parse:
  @fmt("{l} is at {p}")
  case At(l: Label, p: Pos)
  @fmt("{l} is {d} from {from}")
  case Offset(l: Label, d: Pos, from: Label)
  @fmt("{l} is between {l1} and {l2}")
  case Between(l: Label, l1: Label, l2: Label)

import ShovelLoc.*

val cmds = summon[Parse[List[ShovelLoc]]].parse(s).getOrElse(List.empty)

val ats = cmds.collect{ case At(l, p) => l -> p }

val bug: mutable.Map[Label, Pos] = mutable.Map()

bug.addAll(ats.toMap)

while !bug.contains("SHOVEL") do
  val add = cmds.collect {
    case Offset(l, d, f) if bug.contains(f) => l -> (bug(f) + d)
    case Between(l, l1, l2) if bug.contains(l1) && bug.contains(l2) => l -> (bug(l1) + bug(l2)) / 2
  }
  bug.addAll(add)
end while
bug("SHOVEL")

def findBarrel(locationInstructions: List[ShovelLoc]): String = {
  val locations = locationInstructions.flatMap{
      case At(l, _) => Seq(l)
      case Offset(l, _, location) => Seq(l, location)
      case Between(l, location1, location2) => Seq(l, location1, location2)
  }.toSet

  val locationIndices = locations.toSeq.zipWithIndex.toMap

  val zeroRow = Seq.fill(2 * locations.size)(0)

  val (a, b) = locationInstructions.flatMap{
      case At(l, pos) =>
        val locationI = locationIndices(l)
        Seq(
          (zeroRow.updated(2 * locationI, 1), pos.x),
          (zeroRow.updated(2 * locationI + 1, 1), pos.y),
        )
      case Offset(l, offset, location2) =>
        val locationI = locationIndices(l)
        val location2I = locationIndices(location2)
        // location = offset + location2  ==>  location - location2 = offset
        Seq(
          (zeroRow.updated(2 * locationI, 1).updated(2 * location2I, -1), offset.x),
          (zeroRow.updated(2 * locationI + 1, 1).updated(2 * location2I + 1, -1), offset.y),
        )
      case Between(l, location1, location2) =>
        val locationI = locationIndices(l)
        val location1I = locationIndices(location1)
        val location2I = locationIndices(location2)
        // location = (location1 + location2) / 2  ==>  2*location = location1 + location2  ==>  2*location - location1 - location2 = 0
        Seq(
          (zeroRow.updated(2 * locationI, 2).updated(2 * location1I, -1).updated(2 * location2I, -1), 0),
          (zeroRow.updated(2 * locationI + 1, 2).updated(2 * location1I + 1, -1).updated(2 * location2I + 1, -1), 0),
        )
  }.unzip

  val sol = DenseGaussian.solve(a.toIndexedSeq, b.toIndexedSeq).get
  val locationXI = locationIndices("X")
  val x = sol.fixed(2 * locationXI).get
  val y = sol.fixed(2 * locationXI + 1).get
  s"$x,$y"
}
findBarrel(cmds)
