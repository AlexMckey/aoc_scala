import mckey_lib.collection.sumMap

val sample = "2333133121414131402"

final case class Extent(id: Long, pos: Int, len: Int):
  def value: Long =
    id * (pos.toLong * len + len.toLong * (len - 1) / 2)

  def inBlank(extent: Extent): Extent =
    copy(pos = extent.pos, len = len min extent.len)

  def dropLeft(n: Int): Extent =
    copy(pos = pos + n, len = len - n)

  def dropRight(n: Int): Extent =
    copy(len = len - n)

def parse(input: String): (Vector[Extent], Vector[Extent]) =
  input.trim.toVector
    .foldLeft((true, 0, 0, (Vector.empty[Extent], Vector.empty[Extent]))):
      case ((true, index, pos, (files, blanks)), char) =>
        val len = char.asDigit
        (false, index, pos + len, (Extent(index.toLong, pos, len) +: files, blanks))
      case ((false, index, pos, (files, blanks)), char) =>
        val len = char.asDigit
        (true, index + 1, pos + len, (files, blanks :+ Extent(index.toLong, pos, len)))
    ._4

def denseChecksum(input: (Vector[Extent], Vector[Extent])): Long =
  Iterator
    .unfold(input):
      case (file +: files, blank +: blanks) if blank.pos < file.pos =>
        if blank.len == file.len then Some(file.inBlank(blank), (files, blanks))
        else if blank.len < file.len then Some(file.inBlank(blank), (file.dropRight(blank.len) +: files, blanks))
        else Some(file.inBlank(blank), (files, blank.dropLeft(file.len) +: blanks))
      case (file +: files, blanks) =>
        Some(file, (files, blanks))
      case _ =>
        None
    .sumMap(_.value)

def sparseChecksum(input: (Vector[Extent], Vector[Extent])): Long =
  Iterator
    .unfold(input):
      case (file +: files, blanks) =>
        blanks.span(blank => blank.pos >= file.pos || blank.len < file.len) match
          case (pre, blank +: post) =>
            val insert =
              if file.len == blank.len then Vector.empty
              else Vector(blank.dropLeft(file.len))
            Some(file.inBlank(blank), (files, pre ++ insert ++ post))
          case _ =>
            Some(file, (files, blanks))
      case _ =>
        None
    .sumMap(_.value)

val input = parse(sample)
denseChecksum(input)
sparseChecksum(input)

sample.forall(_.isDigit)
