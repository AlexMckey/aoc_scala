import mckey_lib.aoc.*
import mckey_lib.algo.*
import year2019.day06.*

val sample =
  """COM)B
    |B)C
    |C)D
    |D)E
    |E)F
    |B)G
    |G)H
    |D)I
    |E)J
    |J)K
    |K)L
    |K)YOU
    |I)SAN""".stripMargin

val orbits = Parse.unsafe[Input](sample)

val children = orbits.groupMap(_.parent.value)(_.child.value)
val childNeighbors: Neighbors[String] = children.getOrElse(_, Nil)
val totalOrbits = BFS("COM", childNeighbors).traverse.values.sum

val graph =
  orbits.foldLeft(Map.empty[String, List[String]].withDefaultValue(Nil)):
    case (acc, Orbit(parent, child)) =>
      acc
        .updated(parent.value, child.value :: acc(parent.value))
        .updated(child.value, parent.value :: acc(child.value))

val orbitNeighbors: Neighbors[String] = graph.getOrElse(_, Nil)
val transfers = BFS("YOU", orbitNeighbors).distanceTo("SAN").map(_ - 2)

assert(totalOrbits == 54)
assert(transfers.contains(4))
