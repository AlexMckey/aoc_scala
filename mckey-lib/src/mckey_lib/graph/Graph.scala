package mckey_lib.graph

import mckey_lib.Neighbors
import mckey_lib.traverse.{BFS, TSort}

case class Edge[V](from: V, to: V) derives CanEqual:
  override def toString: String = s"$from->$to"
  def reverse: Edge[V] = Edge(to, from)

class Graph[V] (
                 val outgoingEdges: Map[V, Set[Edge[V]]],
                 val incomingEdges: Map[V, Set[Edge[V]]],
                 val vertices: Set[V]
               )(using CanEqual[V, V]) derives CanEqual:

  override def equals(other: Any): Boolean = other match
    case o: Graph[V] @unchecked => vertices == o.vertices && edges == o.edges
    case _ => false

  override def hashCode(): Int =
    31 * vertices.hashCode() + edges.hashCode()

  def edges: Set[Edge[V]] = outgoingEdges.values.flatten.toSet

  def bidirectional: Graph[V] =
    Graph.fromEdges(edges ++ edges.map(_.reverse))

  /** Enumerates every simple path from `start` to `goal`.
    *
    * This can take exponential time and produce exponentially many paths.
    * Use [[shortestPaths]] when only shortest paths are needed.
    */
  def paths(start: V, goal: V): Iterator[List[Edge[V]]] =
    def rec(curr: V, visited: Set[V], currentPath: List[Edge[V]]): Iterator[List[Edge[V]]] =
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
  def shortestPaths(start: V, goal: V): Iterator[List[Edge[V]]] =
    ShortestPaths(start, goal, outgoingEdges.getOrElse(_, Set.empty), _.from, _.to)

  /** Topologically sorts the graph in O(V + E), or reports the first detected cycle.
    *
    * Edge orientation: `A -> B` means **A comes before B** in a valid order.
    * Implemented via [[TSort]] with dependency map `v -> incomingNeighbors(v)`.
    */
  def toposort: Either[String, List[V]] =
    val dependencies = vertices.iterator.map(v => v -> incomingNeighbors(v)).toMap
    TSort(vertices, dependencies)

  /** Outgoing adjacency as a [[Neighbors]] function for [[BFS]] / [[mckey_lib.traverse.DFS]]. */
  def asNeighbors: Neighbors[V] = neighbors

  def bfs(start: V): BFS[V] = BFS(start, asNeighbors)

  def neighbors(v: V): Set[V] = outgoingEdges.getOrElse(v, Set.empty).map(_.to)
  def incomingNeighbors(v: V): Set[V] = incomingEdges.getOrElse(v, Set.empty).map(_.from)
  def degree(v: V): Int = outgoingEdges.getOrElse(v, Set.empty).size
  def inDegree(v: V): Int = incomingEdges.getOrElse(v, Set.empty).size
  def hasEdge(from: V, to: V): Boolean = outgoingEdges.getOrElse(from, Set.empty).exists(_.to == to)
  def hasVertex(v: V): Boolean = vertices.contains(v)
  def vertexCount: Int = vertices.size
  def edgeCount: Int = edges.size
  def isEmpty: Boolean = vertices.isEmpty
  def nonEmpty: Boolean = !isEmpty

  /** Strongly connected components (Kosaraju), each component as a set of vertices. */
  def stronglyConnectedComponents: List[Set[V]] =
    SCC.kosaraju(vertices, neighbors, incomingNeighbors)

object Graph:
  def fromEdges[V](edges: IterableOnce[Edge[V]])(using CanEqual[V, V]): Graph[V] =
    val edgeList = edges.iterator.toList
    val vertices = edgeList.flatMap(e => List(e.from, e.to)).toSet
    val outgoing = edgeList.groupBy(_.from).map((k, v) => k -> v.toSet)
    val incoming = edgeList.groupBy(_.to).map((k, v) => k -> v.toSet)
    new Graph[V](outgoing, incoming, vertices)

  def empty[V](using CanEqual[V, V]): Graph[V] = new Graph[V](Map.empty, Map.empty, Set.empty)
