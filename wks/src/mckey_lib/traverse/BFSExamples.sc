import mckey_lib.traverse.BFS

val bfsExamples = {
val graph = Map(
  "A" -> List("B", "C"),
  "B" -> List("D"),
  "C" -> List("E"),
  "D" -> List("F"),
  "E" -> List("F"),
  "F" -> Nil
)

def neighbors(node: String): Iterable[String] =
  graph.getOrElse(node, Nil)

val bfs = BFS("A", neighbors)

println(s"Distance to F: ${bfs.distanceTo("F")}")
println(s"Shortest path to F: ${bfs.findPath("F")}")
println(s"Path with distances: ${bfs.findPathWithCost("F")}")
println(s"All reachable nodes: ${bfs.floodFill}")

val undirected = Map(
  1 -> Set(2),
  2 -> Set(1),
  3 -> Set(4),
  4 -> Set(3),
  5 -> Set.empty[Int]
)

val components = BFS.components(undirected.keySet)(node => undirected(node))
println(s"Connected components: $components")
}
