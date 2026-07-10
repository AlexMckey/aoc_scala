import year2024.day17.*

val outputSample = Computer(Registers(729, 0, 0), Vector(0, 1, 5, 4, 3, 0))
val quineSample = Computer(Registers(2024, 0, 0), Vector(0, 3, 5, 4, 3, 0))

assert(Day17.part1(outputSample) == Right("4,6,3,5,6,3,5,2,1,0"))
assert(Day17.part2(quineSample) == Right(117440L))
