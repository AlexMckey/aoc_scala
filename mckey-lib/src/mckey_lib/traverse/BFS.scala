package mckey_lib.traverse

import mckey_lib.Neighbors

import scala.annotation.tailrec
import scala.collection.mutable

final class BFS[A](val start: A, private val neighbors: Neighbors[A]) extends PathSearch[A]:

  private final case class RunResult(found: Option[(A, Int)],
                                     distances: mutable.Map[A, Int],
                                     cameFrom: Option[mutable.Map[A, A]])

  private def run(goal: Option[(A, Int) => Boolean], trackParents: Boolean): RunResult =
    val distances = mutable.Map[A, Int](start -> 0)
    val cameFrom = Option.when(trackParents)(mutable.Map.empty[A, A])
    val toVisit = mutable.Queue[A](start)
    var found = Option.empty[(A, Int)]

    while toVisit.nonEmpty && found.isEmpty do
      val current = toVisit.dequeue()
      val distance = distances(current)

      if goal.exists(_(current, distance)) then
        found = Some(current -> distance)
      else
        for neighbor <- neighbors(current) do
          if !distances.contains(neighbor) then
            distances(neighbor) = distance + 1
            cameFrom.foreach(_(neighbor) = current)
            toVisit.enqueue(neighbor)

    RunResult(found, distances, cameFrom)

  override def search(goal: (A, Int) => Boolean): Option[(A, Int)] =
    run(Some(goal), trackParents = false).found

  override def traverse: Map[A, Int] =
    run(None, trackParents = false).distances.toMap

  override def traverse(target: A): Map[A, Int] =
    run(Some((node, _) => node == target), trackParents = false).distances.toMap

  override def findPath(goal: A => Boolean): List[A] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((target, _)), Some(cameFrom)) => Search.reconstructPath(target, cameFrom)
      case _                                   => Nil

  override def findPathWithCost(goal: A => Boolean): List[(A, Int)] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((target, _)), Some(cameFrom)) =>
        Search.withCosts(Search.reconstructPath(target, cameFrom), result.distances)
      case _ => Nil

  def floodFill: Set[A] =
    val seen = mutable.Set[A](start)
    val toVisit = mutable.Queue[A](start)

    while toVisit.nonEmpty do
      val current = toVisit.dequeue()
      for neighbor <- neighbors(current) do
        if seen.add(neighbor) then toVisit.enqueue(neighbor)

    seen.toSet

end BFS

object BFS:
  def apply[A](start: A, neighbors: Neighbors[A]): BFS[A] =
    new BFS(start, neighbors)

  def floodFill[A](start: A, neighbors: Neighbors[A]): Set[A] =
    BFS(start, neighbors).floodFill

  def components[A](starts: Set[A])(neighbors: Neighbors[A]): List[Set[A]] =
    @tailrec
    def loop(remaining: Set[A], result: List[Set[A]]): List[Set[A]] =
      remaining.headOption match
        case None => result
        case Some(start) =>
          val component = floodFill(start, neighbors)
          loop(remaining -- component, component :: result)

    loop(starts, Nil)
