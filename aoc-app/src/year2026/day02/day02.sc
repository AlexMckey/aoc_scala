import mckey_lib.collection.IterableOps.countItems

//val p = "obbvb"
val p = "rybryb"

val colors = "roygbv"
val len = colors.length

def jump(ch: Char): Int = (colors :+ colors.head).indexOf(ch, 1)

p.map(jump)
val is = p.countItems.toList.map((ch, cnt) => cnt -> jump(ch))
  .sortBy(_._2)(using Ordering.Int.reverse)

is.fold(0 -> 0){ case ((acc_sum, acc_pos), (cur_cnt, cur_pos)) =>
  println(s"$acc_sum, $acc_pos")
  acc_sum + (cur_cnt - 1) * 6 + (if cur_pos == 6 then 6 else (6 + cur_pos - acc_pos) % 6) -> cur_pos}  

(colors :+ colors.head).zipWithIndex.drop(1)
  .map: (ch, pos) =>
    p.count(_ == ch) -> pos
