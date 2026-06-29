package mckey_lib.traverse

import scala.collection.mutable
import scala.util.boundary

object TSort:

  private final case class Frame[A](node: A, dependencies: Iterator[A])

  /** Topologically sorts a dependency graph where graph(node) contains node dependencies. */
  def apply[A](nodes: Iterable[A], graph: Map[A, Iterable[A]]): Either[String, List[A]] =
    val state = mutable.Map.empty[A, Byte].withDefaultValue(0)
    val result = mutable.ListBuffer.empty[A]
    val stack = mutable.Stack.empty[Frame[A]]

    boundary:
      for root <- nodes do
        if state(root) == 0 then
          state(root) = 1
          stack.push(Frame(root, graph.getOrElse(root, Nil).iterator))

          while stack.nonEmpty do
            val frame = stack.top
            if frame.dependencies.hasNext then
              val dependency = frame.dependencies.next()
              state(dependency) match
                case 0 =>
                  state(dependency) = 1
                  stack.push(Frame(dependency, graph.getOrElse(dependency, Nil).iterator))
                case 1 =>
                  boundary.break(Left(s"Cycle detected at node: $dependency"))
                case _ => ()
            else
              stack.pop()
              state(frame.node) = 2
              result += frame.node

      Right(result.toList)

  def fromEdges[A](edges: Iterable[(A, A)]): Either[String, List[A]] =
    val edgeList = edges.toList
    val graph = edgeList.groupMap(_._1)(_._2)
    val allNodes = edgeList.iterator.flatMap((from, to) => Iterator(from, to)).toSet
    apply(allNodes, graph)
