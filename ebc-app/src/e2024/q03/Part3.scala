package e2024.q03

import mckey_lib.ebc.*
import mckey_lib.syntax.*
import mckey_lib.grid.CharGrid
import Digging.*
import mckey_lib.geometry.grid.Dirs

object Part3 extends Part[CharGrid]:
  override val tests = List(
    PartTest("Sample3",
      "..........\n..###.##..\n...####...\n..######..\n..######..\n...####...\n..........",
      Some(29))
  )
  override val expected = Some(10438)

  override def solve(gridMap: CharGrid): EResult =
    findDugOut(gridMap, includeDiagonal = true).toRight

@main def run3(): Unit = Quest03.runPart(3)

//Year 2024 Quest 03: Mining Maestro
//   === TEST: Part 3 Sample1 ===
// [V] Part 3: 29
//
//=== Running on Real Data ===
//Year 2024 Quest 03: Mining Maestro
// [V] Part 3: Parse [ 3.83ms |  580,70KB ] Solve [ 37.5ms |    1,97MB ] -> 10438
