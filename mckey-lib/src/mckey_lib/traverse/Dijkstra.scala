package mckey_lib.traverse

import mckey_lib.NeighborsWithCost

import scala.collection.mutable

/** Shortest-path search for graphs with non-negative edge costs.
  * Paths whose total cost exceeds `Int.MaxValue` are not representable and are skipped.
  */
final class Dijkstra[A](val start: A, private val neighbors: NeighborsWithCost[A]) extends PathSearch[A]:

  private final case class Entry(node: A, cost: Int)

  private given Ordering[Entry] with
    override def compare(left: Entry, right: Entry): Int =
      Integer.compare(right.cost, left.cost)

  private final case class RunResult(found: Option[(A, Int)],
                                     bestCost: mutable.Map[A, Int],
                                     cameFrom: Option[mutable.Map[A, A]])

  private def addCost(current: Int, edge: Int): Option[Int] =
    require(edge >= 0, s"Dijkstra requires non-negative edge costs, got $edge")
    val candidate = current.toLong + edge
    Option.when(candidate <= Int.MaxValue)(candidate.toInt)

  private def run(goal: Option[(A, Int) => Boolean], trackParents: Boolean): RunResult =
    val bestCost = mutable.Map[A, Int](start -> 0)
    val cameFrom = Option.when(trackParents)(mutable.Map.empty[A, A])
    val toVisit = mutable.PriorityQueue(Entry(start, 0))
    var found = Option.empty[(A, Int)]

    while toVisit.nonEmpty && found.isEmpty do
      val entry = toVisit.dequeue()

      if bestCost.get(entry.node).contains(entry.cost) then
        if goal.exists(_(entry.node, entry.cost)) then
          found = Some(entry.node -> entry.cost)
        else
          for (neighbor, edgeCost) <- neighbors(entry.node) do
            addCost(entry.cost, edgeCost).foreach: candidate =>
              if bestCost.get(neighbor).forall(candidate < _) then
                bestCost(neighbor) = candidate
                cameFrom.foreach(_(neighbor) = entry.node)
                toVisit.enqueue(Entry(neighbor, candidate))

    RunResult(found, bestCost, cameFrom)

  override def search(goal: (A, Int) => Boolean): Option[(A, Int)] =
    run(Some(goal), trackParents = false).found

  override def traverse: Map[A, Int] =
    run(None, trackParents = false).bestCost.toMap

  override def traverse(target: A): Map[A, Int] =
    run(Some((node, _) => node == target), trackParents = false).bestCost.toMap

  override def findPath(goal: A => Boolean): Option[List[A]] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((target, _)), Some(cameFrom)) => Some(Search.reconstructPath(target, cameFrom))
      case _                                   => None

  override def findPathWithCost(goal: A => Boolean): Option[List[(A, Int)]] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((target, _)), Some(cameFrom)) =>
        Some(Search.withCosts(Search.reconstructPath(target, cameFrom), result.bestCost))
      case _ => None

end Dijkstra

/** Dijkstra with `Long` edge costs (soft bridge to [[mckey_lib.queue.PriorityQueue]]).
  *
  * Same call shape as Int [[Dijkstra]]: `Dijkstra.long(start, neighbors).distanceTo(target)`.
  * Path reconstruction is not provided — only minimum distance.
  */
final class DijkstraLong[A](val start: A, private val neighbors: A => Iterable[(A, Long)]):
  /** Minimum total cost from [[start]] to `target`, if reachable. */
  def distanceTo(target: A): Option[Long] =
    import mckey_lib.queue.{Priority, PriorityQueue}
    given Priority[A, A, Long] = Priority.least[A, Long, A](identity)
    PriorityQueue
      .dijkstraOpt(start):
        node =>
          if node == target then Right(())
          else Left(neighbors(node))
      .map(_._2)

  def search(target: A): Option[(A, Long)] =
    distanceTo(target).map(target -> _)

  def hasPathTo(target: A): Boolean =
    distanceTo(target).isDefined

object Dijkstra:
  def apply[A](start: A, neighbors: NeighborsWithCost[A]): Dijkstra[A] =
    new Dijkstra(start, neighbors)

  /** Weighted search with `Long` costs when totals may exceed `Int.MaxValue`.
    *
    * Prefer the Int [[Dijkstra]] / [[PathSearch]] API when costs fit in `Int`.
    *
    * {{{
    * Dijkstra.long(start, neighbors).distanceTo(goal)
    * }}}
    */
  def long[A](start: A, neighbors: A => Iterable[(A, Long)]): DijkstraLong[A] =
    DijkstraLong(start, neighbors)
