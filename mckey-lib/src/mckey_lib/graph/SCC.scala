package mckey_lib.graph

import scala.collection.mutable

/** Strongly connected components for directed graphs. */
object SCC:

  /** Kosaraju's algorithm: two DFS passes on `neighbors` and `incoming`.
    *
    * @return components in an implementation-defined order
    */
  def kosaraju[V](
      vertices: Iterable[V],
      neighbors: V => Iterable[V],
      incoming: V => Iterable[V]
  ): List[Set[V]] =
    val order = mutable.ListBuffer.empty[V]
    val seen = mutable.Set.empty[V]

    def visitFinish(node: V): Unit =
      if seen.add(node) then
        neighbors(node).foreach(visitFinish)
        order += node

    vertices.foreach(visitFinish)

    val assigned = mutable.Set.empty[V]
    val components = mutable.ListBuffer.empty[Set[V]]

    def collect(node: V, acc: mutable.Set[V]): Unit =
      if assigned.add(node) then
        acc += node
        incoming(node).foreach(n => collect(n, acc))

    order.reverseIterator.foreach: node =>
      if !assigned.contains(node) then
        val component = mutable.Set.empty[V]
        collect(node, component)
        components += component.toSet

    components.toList

  def kosaraju[V](graph: Graph[V]): List[Set[V]] =
    kosaraju(graph.vertices, graph.neighbors, graph.incomingNeighbors)
