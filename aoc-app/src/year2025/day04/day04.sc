import mckey_lib.geometry.grid.Pos
import mckey_lib.grid.CharGrid

import scala.annotation.tailrec

val sample =
  """..@@.@@@@.
    |@@@.@.@.@@
    |@@@@@.@.@@
    |@.@@@@..@.
    |@@.@@@@.@@
    |.@@@@@@@.@
    |.@.@.@.@@@
    |@.@@@.@@@@
    |.@@@@@@@@.
    |@.@.@@@.@.""".stripMargin

val grid = CharGrid.parser.parse(sample).fold(error => throw IllegalArgumentException(error.toString), identity)
val paperPositions = grid.allPosOf('@').toSet

def paperNeighborCount(papers: Set[Pos])(pos: Pos): Int =
  pos.nearAll.count(papers.contains)

def removable(papers: Set[Pos])(pos: Pos): Boolean =
  paperNeighborCount(papers)(pos) < 4

val initiallyRemovable = paperPositions.filter(removable(paperPositions))
initiallyRemovable.size

def removeAllPossible(papers: Set[Pos]): Int =
  @tailrec
  def rec(current: Set[Pos], removedCount: Int = 0): Int =
    val (toRemove, next) = current.partition(removable(current))
    if toRemove.isEmpty then removedCount
    else rec(next, removedCount + toRemove.size)

  rec(papers)

removeAllPossible(paperPositions)
