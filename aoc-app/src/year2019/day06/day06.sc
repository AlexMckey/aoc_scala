import mckey_lib.Neighbors
import mckey_lib.parser.Parser
import mckey_lib.traverse.BFS

type Orbit = (String, String)
type Input = List[Orbit]

given Parser[Orbit] = Parser.splitAs[Orbit]("\\)")
given Parser[Input] = Parser.lines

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

val orbits = summon[Parser[Input]].parse(sample).toOption.get

val children = orbits.groupMap(_._1)(_._2)
val childNeighbors: Neighbors[String] = children.getOrElse(_, Nil)
val totalOrbits = BFS("COM", childNeighbors).traverse.values.sum

val graph =
  orbits.foldLeft(Map.empty[String, List[String]].withDefaultValue(Nil)):
    case (acc, (parent, child)) =>
      acc
        .updated(parent, child :: acc(parent))
        .updated(child, parent :: acc(child))

val orbitNeighbors: Neighbors[String] = graph.getOrElse(_, Nil)
val transfers = BFS("YOU", orbitNeighbors).distanceTo("SAN").map(_ - 2)

assert(totalOrbits == 54)
assert(transfers.contains(4))
