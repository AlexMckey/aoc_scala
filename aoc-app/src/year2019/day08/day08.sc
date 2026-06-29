import mckey_lib.collection.IterableOps.slidingPairs
import mckey_lib.grid.{CharGrid, Grid, blocks}
import mckey_lib.{Parser, Pos}
import mckey_lib.collection.sumMap
//import Parser.{given}

type ImageLayers = Vector[CharGrid]

val size = Pos(3,2)

val s = "120126719013"

val image: ImageLayers = s.grouped(size.product.toInt).toVector
  .map(Grid.fromValues(size.x, size.y, _))
//  .toVector
//  .map: layer =>
//    layer.grouped(size.x)
//      .toVector
//  .map(CharGrid.fromLines)
image(0).countA('0')
image(1).countA('0')

val layer = image.minBy(_.countA('0'))

extension (cg: CharGrid)
  def check: Int = cg.countA('1') * cg.countA('2')

layer.check

extension (pixAbove: Char)
  def addPixel(pixBelow: Char): Char =
    if pixAbove == '2' then pixBelow else pixAbove

val im1 = CharGrid.fromLines(s.grouped(size.product.toInt).toVector)
val ims = im1.blocks(size).values.toVector
ims(0)
ims(1)
ims
  .slidingPairs.map((l1, l2) => l1.mapPos((p, pix) => pix.addPixel(l2(p)))).head

def addLayers(acc: CharGrid, layers: Iterable[CharGrid], sumCnt: Int = 0): CharGrid =
  if layers.isEmpty || sumCnt >= acc.area then acc
  else
    val allTransparentPos = acc.allPosOf('2').toVector
    println(allTransparentPos)
    val toUpdate = layers.head.iterator.filter((p, _) => allTransparentPos.contains(p)).toVector
    println(toUpdate)
    val cnt = toUpdate.count(_._2 != '2')
    println(cnt)
    val newAcc = acc.updatedAll(toUpdate)
    println(newAcc)
    addLayers(newAcc, layers.tail, sumCnt+cnt)

addLayers(ims.head, ims.tail)
addLayers(image.head, image.tail)

ims.foldLeft(Grid.fill(size)('2'))((l1, l2) => l1.mapPos((p, pix) => pix.addPixel(l2(p))))
image.foldLeft(Grid.fill(size)('2'))((l1, l2) => l1.mapPos((p, pix) => pix.addPixel(l2(p))))