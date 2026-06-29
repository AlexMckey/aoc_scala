import mckey_lib.memo.{Cache, Memo}
import mckey_lib.parser.Parser

type Device = String
type Input = Map[Device, List[Device]]

given Parser[List[Device]] = Parser.splitSeq(" +")
given Parser[(Device, List[Device])] = Parser.splitAs(": ")
given inputParser: Parser[Input] = Parser.lines[(Device, List[Device])].map(_.toMap)

def countPaths(devices: Input, from: Device, via: Set[Device], to: Device = "out"): Long =
  given Cache[Device, Map[Set[Device], Long]] = Cache.empty

  val pathsFrom = Memo.recursive[Device, Map[Set[Device], Long]]: (device, recurse) =>
    val visitedRequired = if via.contains(device) then Set(device) else Set.empty
    if device == to then Map(visitedRequired -> 1L)
    else
      devices
        .getOrElse(device, Nil)
        .flatMap(recurse)
        .groupMapReduce(_._1 ++ visitedRequired)(_._2)(_ + _)

  pathsFrom(from).getOrElse(via, 0L)

val part1Sample =
  """aaa: you hhh
    |you: bbb ccc
    |bbb: ddd eee
    |ccc: ddd eee fff
    |ddd: ggg
    |eee: out
    |fff: out
    |ggg: out
    |hhh: ccc fff iii
    |iii: out""".stripMargin

val part2Sample =
  """svr: aaa bbb
    |aaa: fft
    |fft: ccc
    |bbb: tty
    |tty: ccc
    |ccc: ddd eee
    |ddd: hub
    |hub: fff
    |eee: dac
    |dac: fff
    |fff: ggg hhh
    |ggg: out
    |hhh: out""".stripMargin

val part1Devices = inputParser.parse(part1Sample).toOption.get
val part2Devices = inputParser.parse(part2Sample).toOption.get

assert(countPaths(part1Devices, "you", Set.empty) == 5L)
assert(countPaths(part2Devices, "svr", Set("fft", "dac")) == 2L)
