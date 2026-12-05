import scala.annotation.tailrec

val s = "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???"
val ls = s.split("\n")

def checkZip(pat: String, source: String): Boolean =
  @tailrec
  def rec(ip: Int = 0, is: Int = 0): Boolean = {
    println(s"$ip : $is = ${pat.drop(ip).headOption} ? ${source.drop(is).headOption}")
    if is > source.length-1 then true
    else if ip >= pat.length then rec(0, is)
    else if pat(ip) == source(is) || source(is) == '?' then rec(ip+1, is+1)
    else false
  }

  rec()

checkZip("r", ls.head)
checkZip("rg", ls.head)
checkZip("rgb", ls.head)

checkZip("r", ls(1))
checkZip("v", ls(1))
checkZip("rr", ls(1))
checkZip("vr", ls(1))

val cs = ls(2).filterNot(_=='?')
val vs = for
  i <- cs
  j <- cs
  //k <- cs
yield (i, j/*, k*/)

def isPattern(source: String, patLen: Int): Boolean =
  val pat = source.take(patLen)
  @tailrec
  def rec(pat: String, i: Int): Boolean =
    println(s"$i : $pat = ${pat.drop(i % patLen).headOption} ? ${source.drop(i).headOption}")
    if i >= source.length then true
    else if source(i) == '?' then rec(pat, i + 1)
    else if pat(i % patLen) == '?' then rec(pat.updated(i % patLen, source(i)), i + 1)
    else if source(i) != pat(i % patLen) then false
    else if source(i) == pat(i % patLen) then rec(pat, i + 1)
    else false
  rec(pat, patLen)

isPattern(ls(0), 1)
isPattern(ls.head, 2)
isPattern(ls.head, 3)

isPattern(ls(1), 1)
isPattern(ls(1), 2)
isPattern(ls(1), 3)

isPattern(ls(2), 1)
isPattern(ls(2), 2)
isPattern(ls(2), 3)
isPattern(ls(2), 4)
isPattern(ls(2), 5)

val p1 = "gyg???yr"
isPattern(p1, 1)
isPattern(p1, 2)
isPattern(p1, 3)
isPattern(p1, 4)
isPattern(p1, 5)
isPattern(p1, 6)
isPattern(p1, 7)
isPattern(p1, 8)

def findPatternLen(s: String): Int =
  (1 to s.length).find(isPattern(s, _)).getOrElse(0)

val res = ls.map(findPatternLen)
res.sum