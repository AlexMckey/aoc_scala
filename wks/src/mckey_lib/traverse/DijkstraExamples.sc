import mckey_lib.traverse.Dijkstra

val dijkstraExamples = {
val graph = Map(
  "Start" -> List("A" -> 5, "B" -> 2),
  "A" -> List("Goal" -> 2),
  "B" -> List("A" -> 1, "Goal" -> 10),
  "Goal" -> Nil
)

def neighbors(node: String): Iterable[(String, Int)] =
  graph.getOrElse(node, Nil)

val dijkstra = Dijkstra("Start", neighbors)

println(s"Cheapest goal and cost: ${dijkstra.search("Goal")}")
println(s"Cheapest path: ${dijkstra.findPath("Goal")}")
println(s"Path with cumulative costs: ${dijkstra.findPathWithCost("Goal")}")
println(s"All minimum costs: ${dijkstra.traverse}")
}
