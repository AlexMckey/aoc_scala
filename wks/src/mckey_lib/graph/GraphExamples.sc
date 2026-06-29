import mckey_lib.graph.*

val graphExamples = {
  println("=== Directed graph structure ===")

  val graph = Graph.fromEdges(List(
    Edge("parse", "solve"),
    Edge("parse", "validate"),
    Edge("validate", "solve"),
    Edge("solve", "print")
  ))

  println(s"Vertices: ${graph.vertices}")
  println(s"Edges: ${graph.edges}")
  println(s"Neighbors of parse: ${graph.neighbors("parse")}")
  println(s"Incoming neighbors of solve: ${graph.incomingNeighbors("solve")}")
  println(s"Out-degree / in-degree of solve: ${graph.degree("solve")} / ${graph.inDegree("solve")}")
  println(s"Topological order: ${graph.toposort}")
  println(s"All parse-to-print paths: ${graph.paths("parse", "print").toList}")
  println(s"Shortest parse-to-print paths: ${graph.shortestPaths("parse", "print").toList}")
  println(s"Path from a vertex to itself: ${graph.shortestPaths("parse", "parse").toList}")
  println(s"Unreachable path: ${graph.paths("print", "parse").toList}")

  val undirected = graph.bidirectional
  println(s"Bidirectional graph has solve -> parse: ${undirected.hasEdge("solve", "parse")}")

  println("\n=== Cycle detection during topological sorting ===")

  val cyclic = Graph.fromEdges(List(
    Edge("A", "B"),
    Edge("B", "C"),
    Edge("C", "A")
  ))
  println(cyclic.toposort)

  println("\n=== Labeled graphs ===")

  val routes = LabeledGraph.fromEdges(List(
    LabeledEdge("A", "B", 5),
    LabeledEdge("A", "C", 2),
    LabeledEdge("C", "B", 1),
    LabeledEdge("B", "D", 3),
    LabeledEdge("C", "D", 10)
  ))

  println(s"All labeled routes A -> D: ${routes.paths("A", "D").toList}")
  println(s"Fewest-edge routes A -> D: ${routes.shortestPaths("A", "D").toList}")
  println(s"Labels converted to text: ${routes.mapEdgeLabels(cost => s"$cost minutes").edges}")
}
