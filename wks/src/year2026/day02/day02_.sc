val s = "roygbv"
val p = "obbvb"

val l = s.length
val is = p.map((s+s.head).indexOf(_,1))
p.map(s.indexOf(_))
p.map((s + s.head).indexOf(_) - 1)
"rybryb".map(s.indexOf(_))
"rybryb".map((s+s.head).indexOf(_,1))
(0 +: is).zip(is.tail)
  .map( (p, n) => n - p)
//  .fold(0)( (acc, cur) =>
//    acc + (if cur <= 0 then l + cur else cur)
//  )
(0 +: is).zip(is.tail)
  .map((p, n) => n - p)
  .map(d => (d + l) % l)
  .map(d => if d == 0 then l else d)


def calcPath(p: String): Int =
  val is = 0 +: p.map(s.indexOf(_)).map(d => if d == 0 then l else d).sorted.reverse
  is.zip(is.tail)
    .map((p, n) => n - p)
    .fold(0)((acc, cur) =>
      acc + (if cur <= 0 then l + cur else cur)
    )

def calcPath1(p: String): Int =
  val is = 0 +: p.map(s.indexOf(_))
  is.zip(is.tail).map((p, n) => n - p)
    .map(d => (d + l) % l)
    .map(d => if d == 0 then l else d)
    .sum

def calcPath2(p: String): Int =
  val is = 0 +: p.map(s.indexOf(_)).map(d => if d == 0 then l else d).sorted.reverse
  is.zip(is.tail).map((p, n) => n - p)
    .map(d => (d + l) % l)
    .map(d => if d == 0 then l else d)
    .sum

def calcPath3(p: String): Int =
  val is = 0 +: p.map((s+s.head).indexOf(_,1)).sorted(using Ordering.Int.reverse)
  is.zip(is.tail).map((p, n) => n - p)
    .map(d => (d + l) % l)
    .map(d => if d == 0 then l else d)
    .sum

calcPath(p)
calcPath1(p)
calcPath("roygbv")
calcPath("vbgyor")
calcPath("vvvvvv")

val p1 = "byryrb"
calcPath1("rybryb")
calcPath("rybryb")
calcPath("vrvbvg")
calcPath("groovyyoyo")
calcPath("roygbvroygbvroygbv")
calcPath3("roygbvroygbvroygbv")

val pp = "oyoyryrrboorybovvyyrvvovryorvrbovoryovyvrryyyovrrovvryrorborobovoooyvybvrrbvvrrrobvvoooyorvbroyrryoboyvorvoyoyvrrvyroorvrrrovorvrrvrrrrrvbovbrvbyoryorrrorvbyoyvroororrroooobyrbrrobrvrrrrvooorobvrrovrovooryvyoobvvvrvvvyyroovrovrvbvrovbbyrrrorrbbvorbovyoovvbyoyyovrrrrbrvyrvyrvorrvryrorrrrvbrrvoryvrovyooyrvryrorbovrrvbryryoroboyooroooyyryorrvvryvooyovoboyovyryryyybyovrrvovooryyrryoboybvorrvrbbyvoyorovooyrobyrrryyooovvorvbobbryrrvvvorbrbvoorbrooroovboryvoryyyryobybbrrovoyvoryryrryrooooooyyrvvrvrrooovrvvryvyvrvoyorvyrbbbroyoyoooyroyyyoooryrryvryryvybrrrrbovvborvyyyvrvbvyyybyryryoyvvorvooooboorrooorrryvobbboyorrybrorvoyrrvryvoyrorboyryovoyoooorryrovrvvrrvrboobrvrvrvroobybyrryorvybvoyovrybyrroovrovrrovbyoroorvyvooooyrrooyovrrvborooroyyovbrroyvrbvyyvyoryyoovovoybrobryorovroyoorbvbyvyyrryorboyovoovybororrryvovvoryovoororvvryrrobrovyvovryvyovoryrryrvvvvybyrbyvvvybrrrrborororrrvvyvvorrybvvbyoyrrovrvvorvbrorrovrvrvoorovyvbyrbyboybbovorvborroovbryorvrrorrbvovororyrvyroovooyrbyvyrvvyrvryrvoyvoyyyrovvybyyrobrrrvrvyoorrbvrvyobbyvvyoyoyvryorrrororryvoryyoyvvvbvybrrybo"
calcPath(pp)
calcPath1(pp)
calcPath2(pp)
calcPath3(pp)

extension [A](it: IterableOnce[A])
  def countItems: Map[A, Int] =
    it.iterator.foldLeft(Map.empty[A, Int] withDefaultValue 0):
      (acc, p) => acc + (p -> (acc(p) + 1))

val colors = "roygbv"
val len = colors.length

def jump(ch: Char): Int = (colors :+ colors.head).indexOf(ch, 1)

val i1 = p1.countItems.map((ch,cnt) => (ch, jump(ch), cnt))
i1.toList.sortBy((_,i,_) => i)(using Ordering.Int.reverse)
