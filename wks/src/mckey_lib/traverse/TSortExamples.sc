import mckey_lib.traverse.TSort

val tSortExamples = {
val dependencies = Map(
  "run" -> List("compile"),
  "compile" -> List("generate", "resolve"),
  "generate" -> List("resolve"),
  "resolve" -> Nil
)

val order = TSort(dependencies.keySet, dependencies)
println(s"Dependency order: $order")

val edges = List(
  "bake" -> "mix",
  "mix" -> "buy ingredients",
  "serve" -> "bake"
)

println(s"Order built from edges: ${TSort.fromEdges(edges)}")

val cyclic = Map(
  "A" -> List("B"),
  "B" -> List("C"),
  "C" -> List("A")
)

println(s"Cycle detection: ${TSort(cyclic.keySet, cyclic)}")
}
