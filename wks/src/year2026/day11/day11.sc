import mckey_lib.aoc_sol.input.{Loader, defaultConfig}
import mckey_lib.intervals.{Interval, IntervalSet}
import mckey_lib.parser.Parse
import mckey_lib.syntax.*
import year2026.day11.{Cmd, Op, Rel}

val s = "acc = acc + 48 if acc < 460\nacc = 1538 - acc\nacc = 2109 - acc if acc > 1055\nacc = acc + 513\nacc = acc + -8 if acc > 1554\nacc = 3937 - acc\nacc = 4773 - acc if acc > 2385\nacc = acc + 1 if acc > 2380\nacc = 4765 - acc if acc < 2382\nacc = acc + -1 if acc < 2384\nacc = 4769 - acc if acc < 2385\nacc = acc + -359"
//val s = Loader(defaultConfig).loadData(2026,11)

val Right(cmds) = summon[Parse[List[Cmd]]].parse(s)

val start = IntervalSet.single(Interval.point(2026))

val sp0 = start
cmds(0)
val sp1 = cmds(0)(sp0)
cmds(1)
val sp2 = cmds(1)(sp1)

cmds.foldRight(start)((cmd, acc) => cmd(acc)).length
