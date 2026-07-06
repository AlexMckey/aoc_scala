import mckey_lib.collection.sumMap
import scala.annotation.tailrec

val sample = "2333133121414131402"

case class Segment(from: Int, len: Int, id: Int = -1):
  def isFree: Boolean = id < 0

  def checksum: Long =
    if isFree then 0L
    else id.toLong * len * (2L * from + len - 1) / 2

val segments =
  sample
    .map(_.asDigit)
    .zipWithIndex
    .foldLeft(List.empty[Segment] -> 0):
      case ((acc, pos), (len, idx)) =>
        val segment =
          if idx % 2 == 0 then Segment(pos, len, idx / 2)
          else Segment(pos, len)
        (segment +: acc) -> (pos + len)
    ._1

val (free, files) = segments.partition(_.isFree)
val input = (free.reverse, files)

def dense(free: List[Segment], files: List[Segment]): List[Segment] =
  @tailrec
  def rec(free: List[Segment], files: List[Segment], moved: List[Segment] = List.empty): List[Segment] =
    free.headOption -> files.headOption match
      case (None, _) => files ++ moved
      case (_, None) => moved
      case (Some(Segment(freeStart, _, _)), Some(Segment(fileStart, _, _))) if freeStart > fileStart =>
        files ++ moved
      case (Some(Segment(freeStart, freeLen, _)), Some(Segment(_, fileLen, id))) if freeLen == fileLen =>
        rec(free.tail, files.tail, Segment(freeStart, fileLen, id) +: moved)
      case (Some(Segment(freeStart, freeLen, _)), Some(Segment(_, fileLen, id))) if freeLen > fileLen =>
        rec(Segment(freeStart + fileLen, freeLen - fileLen) +: free.tail, files.tail, Segment(freeStart, fileLen, id) +: moved)
      case (Some(Segment(freeStart, freeLen, _)), Some(Segment(fileStart, fileLen, id))) =>
        rec(free.tail, Segment(fileStart, fileLen - freeLen, id) +: files.tail, Segment(freeStart, freeLen, id) +: moved)

  rec(free, files)

def sparse(free: List[Segment], files: List[Segment]): List[Segment] =
  @tailrec
  def rec(free: List[Segment], files: List[Segment], moved: List[Segment] = List.empty): List[Segment] =
    if free.isEmpty then files ++ moved
    else
      val freeSegment = free.head
      files.find(file => file.len <= freeSegment.len && file.from > freeSegment.from) match
        case None => rec(free.tail, files, moved)
        case Some(file) if file.len == freeSegment.len =>
          rec(free.tail, files.filterNot(_ == file), Segment(freeSegment.from, file.len, file.id) +: moved)
        case Some(file) =>
          rec(
            Segment(freeSegment.from + file.len, freeSegment.len - file.len) +: free.tail,
            files.filterNot(_ == file),
            Segment(freeSegment.from, file.len, file.id) +: moved
          )

  rec(free, files)

val denseResult = dense(input._1, input._2)
denseResult.sumMap(_.checksum)

val sparseResult = sparse(input._1, input._2)
sparseResult.sumMap(_.checksum)
