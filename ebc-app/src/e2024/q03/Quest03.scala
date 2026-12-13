package e2024.q03

import e2024.Year2024Quest

object Quest03 extends Year2024Quest(3, "Mining Maestro"):
  val part1 = Part1
  val part2 = Part2
  val part3 = Part3

@main def run(): Unit = Quest03.runAllParts

//Year 2024 Quest 03: Mining Maestro
//   === TEST: Part 1 Sample1 ===
// [V] Part 1: 35
//   === TEST: Part 3 Sample1 ===
// [V] Part 3: 29
//
//=== Running on Real Data ===
//Year 2024 Quest 03: Mining Maestro
// [V] Part 1: Parse [ 0.34ms |  580,73KB ] Solve [ 4.08ms |  225,55KB ] -> 134
// [V] Part 2: Parse [ 2.92ms |  116,18KB ] Solve [ 16.0ms |    1,10MB ] -> 2606
// [V] Part 3: Parse [ 1.99ms |  150,52KB ] Solve [ 28.6ms |    1,90MB ] -> 10438
