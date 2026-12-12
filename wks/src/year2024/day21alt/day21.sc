val sample = """029A
               |980A
               |179A
               |456A
               |379A""".stripMargin

val codes = sample.linesIterator.toList
assert(codes.map(_.init.toLong).sum == 2023L)
