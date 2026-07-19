package mckey_lib.traverse

import mckey_lib.NeighborsWithCost

import scala.collection.mutable

/** Shortest-path search for graphs with non-negative edge costs.
  *
  * The heuristic must be non-negative and zero at `target`; early target search also requires it to be admissible.
  * Paths whose total cost exceeds `Int.MaxValue` are not representable and are skipped.
  */
final class AStar[A](val start: A,
                     val target: A,
                     private val neighbors: NeighborsWithCost[A],
                     private val heuristic: (A, A) => Int):

  private final case class Entry(node: A, cost: Int, estimatedTotalCost: Long)

  private given Ordering[Entry] with
    override def compare(left: Entry, right: Entry): Int =
      val byEstimate = java.lang.Long.compare(right.estimatedTotalCost, left.estimatedTotalCost)
      if byEstimate != 0 then byEstimate
      else Integer.compare(left.cost, right.cost)

  private final case class RunResult(found: Option[(A, Int)],
                                     bestCost: mutable.Map[A, Int],
                                     cameFrom: Option[mutable.Map[A, A]])

  private def addCost(current: Int, edge: Int): Option[Int] =
    require(edge >= 0, s"A* requires non-negative edge costs, got $edge")
    val candidate = current.toLong + edge
    Option.when(candidate <= Int.MaxValue)(candidate.toInt)

  private def estimate(node: A, cost: Int): Long =
    val remaining = heuristic(node, target)
    require(remaining >= 0, s"A* requires a non-negative heuristic, got $remaining for $node")
    if node == target then require(remaining == 0, s"A* heuristic must be zero at target, got $remaining")
    cost.toLong + remaining

  private def run(stopAtTarget: Boolean, trackParents: Boolean): RunResult =
    val bestCost = mutable.Map[A, Int](start -> 0)
    val cameFrom = Option.when(trackParents)(mutable.Map.empty[A, A])
    val toVisit = mutable.PriorityQueue(Entry(start, 0, estimate(start, 0)))
    var found = Option.empty[(A, Int)]

    while toVisit.nonEmpty && found.isEmpty do
      val entry = toVisit.dequeue()

      if bestCost.get(entry.node).contains(entry.cost) then
        if stopAtTarget && entry.node == target then
          found = Some(entry.node -> entry.cost)
        else
          for (neighbor, edgeCost) <- neighbors(entry.node) do
            addCost(entry.cost, edgeCost).foreach: candidate =>
              if bestCost.get(neighbor).forall(candidate < _) then
                bestCost(neighbor) = candidate
                cameFrom.foreach(_(neighbor) = entry.node)
                toVisit.enqueue(Entry(neighbor, candidate, estimate(neighbor, candidate)))

    RunResult(found, bestCost, cameFrom)

  def search: Option[(A, Int)] =
    run(stopAtTarget = true, trackParents = false).found

  def findPath: Option[List[A]] =
    val result = run(stopAtTarget = true, trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((foundTarget, _)), Some(cameFrom)) =>
        Some(Search.reconstructPath(foundTarget, cameFrom))
      case _ => None

  def findPathWithCost: Option[List[(A, Int)]] =
    val result = run(stopAtTarget = true, trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((foundTarget, _)), Some(cameFrom)) =>
        Some(Search.withCosts(Search.reconstructPath(foundTarget, cameFrom), result.bestCost))
      case _ => None

  def traverse: Map[A, Int] =
    run(stopAtTarget = false, trackParents = false).bestCost.toMap

  def traverseToTarget: Map[A, Int] =
    run(stopAtTarget = true, trackParents = false).bestCost.toMap

end AStar

object AStar:
  def apply[A](start: A,
               target: A,
               neighbors: NeighborsWithCost[A],
               heuristic: (A, A) => Int): AStar[A] =
    new AStar(start, target, neighbors, heuristic)
