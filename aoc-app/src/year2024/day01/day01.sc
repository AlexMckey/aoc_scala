import year2024.day01.{Day01, Input}

val sample = "3   4\n4   3\n2   5\n1   3\n3   9\n3   3"

val parsed: Input = Day01.parse(sample).toOption.get
val (left, right) = parsed.unzip

left.sorted.zip(right.sorted).map((a, b) => (a - b).abs).sum
Day01.part1(parsed)
Day01.part2(parsed)
