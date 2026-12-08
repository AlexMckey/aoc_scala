import scala.annotation.tailrec
import mckey_lib.aoc_sol.input.{Loader, defaultConfig}
import mckey_lib.ops.LongOps.{triangular, triangularRoot}
import mckey_lib.parser.{Parse, Word, fmt}

given Parse[String] = summon[Parse[Word]].map(_.value)

@fmt("Seed: {seed}\nPassword start: {from}\nPassword length: {len}")
case class Input(seed: String, from: Long, len: Int) derives Parse

//val s = "Seed: abcde\nPassword start: 60\nPassword length: 8"
val s = Loader(defaultConfig).loadData(2026,8).getOrElse("")

val Right(input) = summon[Parse[Input]].parse(s)
val pars = s.split("\n").flatMap(_.split(": ").drop(1))
val ps = pars.head
val st = pars(1).toInt
val sl = pars(2).toInt

def passGen(input: Input): String =
  @tailrec
  def rec(acc: String, i: Int = 1): String = {
    println(s"$i : $acc")
    if acc.length >= input.from + input.len then acc
    else
      val pref = acc.substring(i-1, i + i - 1)
      rec(acc + pref.reverse, i+1)
  }

  rec(input.seed)

val res = passGen(input)
res.slice(st - 1, st + sl - 1)

def findPassword(input: Input): String =
  @tailrec
  def find(i: Long): Char =
    if i < input.seed.length then input.seed(i.toInt)
    else
      val n = i - input.seed.length
      val step = triangularRoot(n)
      val newI = step + (step - (n - triangular(step)))
      find(newI)

  Seq.tabulate(input.len)(i => find(input.from + i - 1)).mkString

findPassword(input)
findPassword(input.copy(from = input.from + 100000000000000L))
