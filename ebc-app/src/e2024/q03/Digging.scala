package e2024.q03

import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.grid.CharGrid

import scala.annotation.tailrec

object Digging:
  def findDugOut(g: CharGrid, includeDiagonal: Boolean = false): Int =
    @tailrec
    def rec(dig: Set[Pos], acc: Int = 0): Int =
      if dig.isEmpty then acc
      else
        val newDig = dig.filter(p => (if includeDiagonal then p.nearAll else p.nearAxis).forall(dig.contains))
        rec(newDig, acc + newDig.size)

    val toDig = g.allPosOf('#').toSet
    rec(toDig, toDig.size)
