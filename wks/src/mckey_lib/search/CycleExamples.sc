import mckey_lib.search.CycleOps

val cycleExamples = {
// 0, 1, 2, 3, 1, 2, 3, ...
val repeating = Iterator.iterate(0):
  case 0 => 1
  case 1 => 2
  case 2 => 3
  case _ => 1

val cycle = CycleOps.detectCycle(repeating)
println(s"Cycle start and period: $cycle")

val target = 1_000_000_000L
val equivalent =
  CycleOps.cycledEquivalentIterations(start = 1, cycle = 3, target = target)
println(s"Iteration equivalent to $target: $equivalent")

// The shape repeats every 3 iterations, but its score grows by 10 per period.
def scoreAt(iteration: Int): Int =
  (iteration / 3) * 10 + Vector(0, 2, 5)(iteration % 3)

val largeScore =
  CycleOps.cycledEquivalentValue(start = 0, cycle = 3, target = target, f = scoreAt)

println(s"Score at iteration $target: $largeScore")
}
