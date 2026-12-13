package e2024.q03

import mckey_lib.ebc.*
import mckey_lib.syntax.*
import mckey_lib.grid.CharGrid

import Digging.*

object Part1 extends Part[CharGrid]:
  override val tests = List(
    PartTest("Sample1",
      "..........\n..###.##..\n...####...\n..######..\n..######..\n...####...\n..........",
      Some(35))
  )
  override val expected = Some(134)

  override def solve(gridMap: CharGrid): EResult =
    findDugOut(gridMap).toRight

@main def run1(): Unit = Quest03.runPart(1)

//Year 2024 Quest 03: Mining Maestro
//   === TEST: Part 1 Sample ===
// [V] Part 1: 35
//
//=== Running on Real Data ===
//Year 2024 Quest 03: Mining Maestro
// [V] Part 1: Parse [ 0.33ms |  375,98KB ] Solve [ 2.68ms |  225,58KB ] -> 134
