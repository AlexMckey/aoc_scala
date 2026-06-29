import mckey_lib.traverse.DFS

val dfsExamples = {
val graph = Map(
  "Start" -> List("Left", "Right"),
  "Left" -> List("Goal"),
  "Right" -> List("Middle", "Goal"),
  "Middle" -> List("Goal"),
  "Goal" -> Nil
)

def neighbors(node: String): Iterable[String] =
  graph.getOrElse(node, Nil)

val dfs = DFS("Start", neighbors)

println(s"One depth-first path: ${dfs.findPath("Goal")}")
println(s"Goal search result: ${dfs.search("Goal")}")
println(s"All simple paths: ${dfs.findAllPaths("Goal")}")
}
