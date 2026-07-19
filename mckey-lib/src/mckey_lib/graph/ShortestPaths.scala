package mckey_lib.graph

import scala.collection.mutable

private[graph] object ShortestPaths:
  def apply[V, E](
      start: V,
      goal: V,
      outgoing: V => Iterable[E],
      from: E => V,
      to: E => V
  ): Iterator[List[E]] =
    if start == goal then Iterator.single(Nil)
    else
      val distances = mutable.Map(start -> 0)
      val predecessors = mutable.Map.empty[V, List[E]]
      val toVisit = mutable.Queue(start)
      var goalDistance = Option.empty[Int]

      while toVisit.nonEmpty && goalDistance.forall(distances(toVisit.front) < _) do
        val current = toVisit.dequeue()
        val nextDistance = distances(current) + 1
        for edge <- outgoing(current) do
          val next = to(edge)
          distances.get(next) match
            case None =>
              distances(next) = nextDistance
              predecessors(next) = List(edge)
              toVisit.enqueue(next)
              if next == goal then goalDistance = Some(nextDistance)
            case Some(distance) if distance == nextDistance =>
              predecessors(next) = edge :: predecessors(next)
            case _ => ()

      def buildPaths(current: V): Iterator[List[E]] =
        if current == start then Iterator.single(Nil)
        else predecessors.getOrElse(current, Nil).iterator.flatMap: edge =>
          buildPaths(from(edge)).map(_ :+ edge)

      buildPaths(goal)
