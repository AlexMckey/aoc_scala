package mckey_lib.traverse

import mckey_lib.{Neighbors, NeighborsWithCost}

import scala.collection.mutable

/** Shortest-path search for graphs with non-negative edge costs.
  *
  * `heuristic` estimates the remaining cost from a node. It must be non-negative.
  * A search that stops at a goal also requires the heuristic to be admissible and
  * zero on every node accepted as a goal.
  * Paths whose total cost exceeds `Int.MaxValue` are not representable and are skipped.
  */
final class AStar[A](val start: A,
                     private val neighbors: NeighborsWithCost[A],
                     private val heuristic: A => Int) extends PathSearch[A]:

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

  private def remaining(node: A): Int =
    val value = heuristic(node)
    require(value >= 0, s"A* requires a non-negative heuristic, got $value for $node")
    value

  private def requireZero(node: A): Unit =
    val value = remaining(node)
    require(value == 0, s"A* heuristic must be zero at a goal, got $value for $node")

  private def estimate(node: A, cost: Int): Long =
    cost.toLong + remaining(node)

  private def run(goal: Option[(A, Int) => Boolean], trackParents: Boolean): RunResult =
    val bestCost = mutable.Map[A, Int](start -> 0)
    val cameFrom = Option.when(trackParents)(mutable.Map.empty[A, A])
    val toVisit = mutable.PriorityQueue(Entry(start, 0, estimate(start, 0)))
    var found = Option.empty[(A, Int)]

    while toVisit.nonEmpty && found.isEmpty do
      val entry = toVisit.dequeue()

      if bestCost.get(entry.node).contains(entry.cost) then
        if goal.exists(_(entry.node, entry.cost)) then
          requireZero(entry.node)
          found = Some(entry.node -> entry.cost)
        else
          for (neighbor, edgeCost) <- neighbors(entry.node) do
            addCost(entry.cost, edgeCost).foreach: candidate =>
              if bestCost.get(neighbor).forall(candidate < _) then
                bestCost(neighbor) = candidate
                cameFrom.foreach(_(neighbor) = entry.node)
                toVisit.enqueue(Entry(neighbor, candidate, estimate(neighbor, candidate)))

    RunResult(found, bestCost, cameFrom)

  override def search(goal: (A, Int) => Boolean): Option[(A, Int)] =
    run(Some(goal), trackParents = false).found

  override def search(target: A): Option[(A, Int)] =
    requireZero(target)
    super.search(target)

  override def traverse: Map[A, Int] =
    run(None, trackParents = false).bestCost.toMap

  override def traverse(target: A): Map[A, Int] =
    requireZero(target)
    run(Some((node, _) => node == target), trackParents = false).bestCost.toMap

  override def findPath(goal: A => Boolean): Option[List[A]] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((foundTarget, _)), Some(cameFrom)) => Some(Search.reconstructPath(foundTarget, cameFrom))
      case _                                        => None

  override def findPath(target: A): Option[List[A]] =
    requireZero(target)
    super.findPath(target)

  override def findPathWithCost(goal: A => Boolean): Option[List[(A, Int)]] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((foundTarget, _)), Some(cameFrom)) =>
        Some(Search.withCosts(Search.reconstructPath(foundTarget, cameFrom), result.bestCost))
      case _ => None

  override def findPathWithCost(target: A): Option[List[(A, Int)]] =
    requireZero(target)
    super.findPathWithCost(target)

end AStar

object AStar:
  def apply[A](start: A, neighbors: NeighborsWithCost[A])(heuristic: A => Int): AStar[A] =
    new AStar(start, neighbors, heuristic)

  /** Every edge returned by `neighbors` has cost 1. */
  def uniform[A](start: A, neighbors: Neighbors[A])(heuristic: A => Int): AStar[A] =
    new AStar(start, node => neighbors(node).map(_ -> 1), heuristic)
