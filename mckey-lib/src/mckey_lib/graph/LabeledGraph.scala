package mckey_lib.graph

import scala.annotation.tailrec

case class LabeledEdge[V, E](from: V, to: V, label: E) derives CanEqual:
  override def toString: String = s"$from-[$label]->$to"
  def reverse: LabeledEdge[V, E] = LabeledEdge(to, from, label)

class LabeledGraph[V, E] private (
                                   val outgoingEdges: Map[V, Set[LabeledEdge[V, E]]],
                                   val incomingEdges: Map[V, Set[LabeledEdge[V, E]]],
                                   val vertices: Set[V]
                                 )(using CanEqual[V, V], CanEqual[E, E]) derives CanEqual:

  override def equals(other: Any): Boolean = other match
    case o: LabeledGraph[V, E] @unchecked => vertices == o.vertices && edges == o.edges
    case _ => false

  def edges: Set[LabeledEdge[V, E]] = outgoingEdges.values.flatten.toSet

  def bidirectional: LabeledGraph[V, E] =
    LabeledGraph.fromEdges(edges ++ edges.map(_.reverse))

  /** Enumerates every simple path from `start` to `goal`.
    *
    * This can take exponential time and produce exponentially many paths.
    * Use [[shortestPaths]] when only shortest paths are needed.
    */
  def paths(start: V, goal: V): Iterator[List[LabeledEdge[V, E]]] =
    def rec(curr: V, visited: Set[V], currentPath: List[LabeledEdge[V, E]]): Iterator[List[LabeledEdge[V, E]]] =
      if curr == goal then Iterator(currentPath.reverse)
      else
        val nextEdges = outgoingEdges.getOrElse(curr, Set.empty).filterNot(e => visited.contains(e.to))
        nextEdges.iterator.flatMap { edge =>
          rec(edge.to, visited + edge.to, edge :: currentPath)
        }
    rec(start, Set(start), List.empty)

  /** Finds every shortest unweighted path with BFS.
    *
    * Search takes O(V + E); producing the returned paths additionally costs their total size.
    */
  def shortestPaths(start: V, goal: V): Iterator[List[LabeledEdge[V, E]]] =
    ShortestPaths(start, goal, outgoingEdges.getOrElse(_, Set.empty), _.from, _.to)

  def toposort: Either[String, List[V]] =
    val visited  = scala.collection.mutable.Set.empty[V]
    val visiting = scala.collection.mutable.Set.empty[V]
    val result   = scala.collection.mutable.ListBuffer.empty[V]

    scala.util.boundary:
      def visit(node: V): Unit =
        if visiting.contains(node) then
          scala.util.boundary.break(Left(s"Cycle detected at node: $node"))
        if !visited.contains(node) then
          visiting.add(node)
          for edge <- outgoingEdges.getOrElse(node, Set.empty) do visit(edge.to)
          visiting.remove(node)
          visited.add(node)
          result.prepend(node)

      for v <- vertices do visit(v)
      Right(result.toList)

  def mapEdgeLabels[B](f: E => B)(using CanEqual[B, B]): LabeledGraph[V, B] =
    val newOutgoing = outgoingEdges.view.mapValues(_.map(e => LabeledEdge(e.from, e.to, f(e.label)))).toMap
    val newIncoming = incomingEdges.view.mapValues(_.map(e => LabeledEdge(e.from, e.to, f(e.label)))).toMap
    new LabeledGraph[V, B](newOutgoing, newIncoming, vertices)

object LabeledGraph:
  def fromEdges[V, E](edges: IterableOnce[LabeledEdge[V, E]])(using CanEqual[V, V], CanEqual[E, E]): LabeledGraph[V, E] =
    val edgeList = edges.iterator.toList
    val vertices = edgeList.flatMap(e => List(e.from, e.to)).toSet
    val outgoing = edgeList.groupBy(_.from).map((k, v) => k -> v.toSet)
    val incoming = edgeList.groupBy(_.to).map((k, v) => k -> v.toSet)
    new LabeledGraph[V, E](outgoing, incoming, vertices)

  def empty[V, E](using CanEqual[V, V], CanEqual[E, E]): LabeledGraph[V, E] =
    new LabeledGraph[V, E](Map.empty, Map.empty, Set.empty)
