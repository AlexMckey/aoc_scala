package e2024.q03

import mckey_lib.ebc.*
import mckey_lib.syntax.*
import mckey_lib.grid.CharGrid

import Digging.*

object Part2 extends Part[CharGrid]:
  override val expected = Some(2606)

  override def solve(gridMap: CharGrid): EResult =
    findDugOut(gridMap).toRight

@main def run2(): Unit = Quest03.runPart(2)

//=== Running on Real Data ===
//Year 2024 Quest 03: Mining Maestro
// [V] Part 2: Parse [ 21.6ms |    1,68MB ] Solve [ 39.8ms |    2,66MB ] -> 2606
