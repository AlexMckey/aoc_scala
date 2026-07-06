import scala.annotation.tailrec

val sample = "2333133121414131402"

enum FS(len: Int):
  case File(id: Int, len: Int) extends FS(len)
  case Free(len: Int) extends FS(len)

import FS.*

val fs =
  sample
    .map(_.asDigit)
    .grouped(2)
    .zipWithIndex
    .flatMap:
      case (Seq(file, free), id) => List(File(id, file), Free(free))
      case (Seq(file), id)       => List(File(id, file))
      case _                     => Nil
    .toList

def denseCompact(fs: List[FS]): List[FS] =
  @tailrec
  def rec(curfs: List[FS], acc: List[FS] = List.empty): List[FS] =
    curfs match
      case Nil | Free(_) :: Nil => acc
      case (file @ File(_, _)) +: tail => rec(tail, file +: acc)
      case (init @ Free(_) +: _) :+ Free(_) => rec(init, acc)
      case Free(s) +: middle :+ (file @ File(_, l)) if s == l => rec(middle, file +: acc)
      case Free(s) +: middle :+ (file @ File(_, l)) if s > l => rec(Free(s - l) +: middle, file +: acc)
      case Free(s) +: middle :+ File(id, l) if s < l => rec(middle :+ File(id, l - s), File(id, s) +: acc)
      case _ => acc

  rec(fs).reverse

def sparseCompact(fs: List[FS]): List[FS] =
  @tailrec
  def rec(curfs: List[FS], acc: List[FS] = List.empty): List[FS] =
    curfs match
      case init :+ (free @ Free(_)) => rec(init, free +: acc)
      case init :+ (file @ File(_, l)) =>
        init.span:
          case Free(s) => s < l
          case _       => true
        match
          case (_, Nil) => rec(init, file +: acc)
          case (before, Free(s) +: after) if s == l => rec((before :+ file) ++ after, Free(l) :: acc)
          case (before, Free(s) +: after) => rec((before :+ file :+ Free(s - l)) ++ after, Free(l) :: acc)
          case _ => rec(init, file +: acc)
      case Nil => acc
      case _   => acc

  rec(fs)

def checksum(fs: List[FS]): Long =
  fs.foldLeft(0L -> 0):
    case ((acc, idx), File(id, len)) =>
      (acc + id.toLong * len * (2L * idx + len - 1) / 2) -> (idx + len)
    case ((acc, idx), Free(len)) =>
      acc -> (idx + len)
  ._1

val dense = denseCompact(fs)
checksum(dense)

val sparse = sparseCompact(fs)
checksum(sparse)
