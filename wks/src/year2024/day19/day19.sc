import scala.collection.mutable

val towels = List("r", "wr", "b", "g", "bwu", "rb", "gb", "br")
val designs = List("brwrr", "bggr", "gbbr", "rrbgbr", "ubwu", "bwurrg", "brgr", "bbrgwb")

def memoCount(design: String): Long =
  val cache = mutable.Map.empty[Int, Long]
  def rec(idx: Int): Long = cache.getOrElseUpdate(idx,
    if idx == design.length then 1L
    else towels.iterator.filter(design.startsWith(_, idx)).map(t => rec(idx + t.length)).sum
  )
  rec(0)

def dpCount(design: String): Long =
  val ways = Array.fill(design.length + 1)(0L)
  ways(0) = 1L
  for
    idx <- design.indices
    towel <- towels
    if design.startsWith(towel, idx)
  do ways(idx + towel.length) += ways(idx)
  ways.last

val memoResults = designs.map(memoCount)
val dpResults = designs.map(dpCount)
assert(memoResults == dpResults)
assert(memoResults.count(_ != 0) == 6)
assert(memoResults.sum == 16)
