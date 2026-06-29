import mckey_lib.collection.IterableOps.slidingPairs
import mckey_lib.grid.MapGrid
import mckey_lib.{Parser, Pos}
import mckey_lib.|>

import scala.annotation.tailrec

type ImageLayers = Vector[MapGrid[Char]]

val size = Pos(3,2)

val s = "120126719013"

val s1 = s.grouped(size.product.toInt).toVector
val s2 = s1(0).grouped(size.x).mkString("\n")
MapGrid.parseChars(s2)

val image: ImageLayers = s.grouped(size.product.toInt).toVector
  .map(str => str.grouped(size.x).mkString("\n") |> MapGrid.fromString)
image(0).countA('0')
image(1).countA('0')

val layer = image.minBy(_.countA('0'))

extension (cg: MapGrid[Char])
  def check: Int = cg.countA('1') * cg.countA('2')

layer.check

def addLayers(l1: MapGrid[Char], l2: MapGrid[Char]): MapGrid[Char] =
  l1.mergeWith(l2) {
    case ('2', pix) => pix
    case (pix, _) => pix
  }

image.reduce(addLayers)

@tailrec
def foldLayers(allTransparent: Set[Pos], ls: Vector[MapGrid[Char]], acc: MapGrid[Char]): MapGrid[Char] =
  if allTransparent.isEmpty || ls.isEmpty then acc
  else
    val toAddPixels = ls.head.filterWithPos((p, pix) => allTransparent.contains(p) && pix != '2')
    foldLayers(allTransparent -- toAddPixels.allPos.toSet, ls.tail, acc ++ toAddPixels)

val tr = image(0).allPosOf('2').toSet
val acc = image(0).filter(_ != '2')

foldLayers(tr, image.tail, acc)
