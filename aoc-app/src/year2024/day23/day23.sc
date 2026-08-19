import year2024.day23.{Day23, Edge, LAN}
import mckey_lib.parser.Word

val sample = """kh-tc
  |qp-kh
  |de-cg
  |ka-co
  |yn-aq
  |qp-ub
  |cg-tb
  |vc-aq
  |tb-ka
  |wh-tc
  |yn-cg
  |kh-ub
  |ta-co
  |de-co
  |tc-td
  |tb-wq
  |wh-td
  |ta-ka
  |td-qp
  |aq-cg
  |wq-ub
  |ub-vc
  |de-ta
  |wq-aq
  |wq-vc
  |wh-yn
  |ka-de
  |kh-ta
  |co-tc
  |wh-qp
  |tb-vc
  |td-yn""".stripMargin

val lan = LAN(sample.linesIterator.map(_.split("-")).map { case Array(a, b) => Edge(Word(a), Word(b)) }.toList)
assert(Day23.part1(lan) == Right(7))
assert(Day23.part2(lan) == Right("co,de,ka,ta"))
