import year2025.day10.{Day10, Machine}

val sample =
  """[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}
    |[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}
    |[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}""".stripMargin

val machines = summon[mckey_lib.parser.Parser[List[Machine]]].parse(sample)
val first = machines.toOption.get.head

first.lights.toString
first.lightPressCount
machines.toOption.get.map(_.lightPressCount)

def validMachine(machine: Machine): Boolean =
  machine.joltage.length == machine.lights.size &&
    machine.buttons.flatten.forall(i => i >= 0 && i < machine.lights.size)

machines.toOption.get.forall(validMachine)
