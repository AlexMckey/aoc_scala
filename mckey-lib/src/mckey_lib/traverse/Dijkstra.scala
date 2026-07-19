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

  override def findPath(goal: A => Boolean): List[A] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((target, _)), Some(cameFrom)) => Search.reconstructPath(target, cameFrom)
      case _                                   => Nil

  override def findPathWithCost(goal: A => Boolean): List[(A, Int)] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((target, _)), Some(cameFrom)) =>
        Search.withCosts(Search.reconstructPath(target, cameFrom), result.bestCost)
      case _ => Nil

end Dijkstra

object Dijkstra:
  def apply[A](start: A, neighbors: NeighborsWithCost[A]): Dijkstra[A] =
    new Dijkstra(start, neighbors)
