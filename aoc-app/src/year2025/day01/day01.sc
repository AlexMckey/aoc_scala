import mckey_lib.parser.Parser
import Parser.{*, given}
import mckey_lib.ops.IntOps.%%

val s = "L68\nL30\nR48\nL5\nR60\nL55\nL1\nL99\nR14\nL82"

given pl: Parser[List[String]] = Parser.lines

val cmds = pl.parse(s).getOrElse(List.empty)

cmds

def rotation(cmd: String): Int = cmd match
  case s"L$l" => -l.toInt
  case s"R$r" => r.toInt

def dials(cmds: List[String]): List[Int] =
  cmds.scanLeft(50) { (acc, cmd) =>
    (acc + rotation(cmd)) %% 100
  }

rotation(cmds(0))

val ds = dials(cmds)
ds
ds.count(_ == 0)

var c = 50
var r = +1000
var ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = 18
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = 68
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = 50
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = -44
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = -50
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = -55
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = -100
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = -150
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0

c = 50
r = -1000
ra = r.abs
if ra >= (100 - c) then 1 + (ra - c) / 100
else 0