package mckey_lib.traverse

import mckey_lib.Neighbors

import scala.collection.mutable

final class DFS[A](val start: A, private val neighbors: Neighbors[A]) extends PathSearch[A]:

  private final case class RunResult(found: Option[(A, Int)],
                                     depths: mutable.Map[A, Int],
                                     cameFrom: Option[mutable.Map[A, A]])

  private def run(goal: Option[(A, Int) => Boolean], trackParents: Boolean): RunResult =
    val depths = mutable.Map[A, Int](start -> 0)
    val cameFrom = Option.when(trackParents)(mutable.Map.empty[A, A])
    val toVisit = mutable.Stack[A](start)
    var found = Option.empty[(A, Int)]

    while toVisit.nonEmpty && found.isEmpty do
      val current = toVisit.pop()
      val depth = depths(current)

      if goal.exists(_(current, depth)) then
        found = Some(current -> depth)
      else
        for neighbor <- neighbors(current) do
          if !depths.contains(neighbor) then
            depths(neighbor) = depth + 1
            cameFrom.foreach(_(neighbor) = current)
            toVisit.push(neighbor)

    RunResult(found, depths, cameFrom)

  override def search(goal: (A, Int) => Boolean): Option[(A, Int)] =
    run(Some(goal), trackParents = false).found

  /** Discovery-depth map (DFS order). Not shortest-path distances — use [[BFS]] for those. */
  override def traverse: Map[A, Int] =
    run(None, trackParents = false).depths.toMap

  override def traverse(target: A): Map[A, Int] =
    run(Some((node, _) => node == target), trackParents = false).depths.toMap

  /** Discovery depth of `target` in DFS order (not BFS distance). */
  def depthTo(target: A): Option[Int] =
    search(target).map(_._2)

  /** Alias for [[traverse]] emphasising that values are discovery depths. */
  def depths: Map[A, Int] = traverse

  override def findPath(goal: A => Boolean): Option[List[A]] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((target, _)), Some(cameFrom)) => Some(Search.reconstructPath(target, cameFrom))
      case _                                   => None

  override def findPathWithCost(goal: A => Boolean): Option[List[(A, Int)]] =
    val result = run(Some((node, _) => goal(node)), trackParents = true)
    (result.found, result.cameFrom) match
      case (Some((target, _)), Some(cameFrom)) =>
        Some(Search.withCosts(Search.reconstructPath(target, cameFrom), result.depths))
      case _ => None

  def findAllPaths(goal: A => Boolean): List[List[A]] =
    val result = mutable.ListBuffer.empty[List[A]]
    val path = mutable.ArrayBuffer[A](start)
    val inPath = mutable.Set[A](start)

    final case class Frame(node: A, remaining: Iterator[A])

    if goal(start) then List(List(start))
    else
      val stack = mutable.Stack(Frame(start, neighbors(start).iterator))

      while stack.nonEmpty do
        val frame = stack.top
        if frame.remaining.hasNext then
          val next = frame.remaining.next()
          if !inPath.contains(next) then
            path += next
            inPath += next
            if goal(next) then
              result += path.toList
              inPath -= next
              path.remove(path.size - 1)
            else
              stack.push(Frame(next, neighbors(next).iterator))
        else
          val completed = stack.pop().node
          if stack.nonEmpty then
            inPath -= completed
            path.remove(path.size - 1)

      result.toList

  def findAllPaths(target: A): List[List[A]] =
    findAllPaths(_ == target)

end DFS

object DFS:
  def apply[A](start: A, neighbors: Neighbors[A]): DFS[A] =
    new DFS(start, neighbors)

  def findAllPaths[A](start: A, neighbors: Neighbors[A])(goal: A => Boolean): List[List[A]] =
    DFS(start, neighbors).findAllPaths(goal)

  def findAllPaths[A](start: A, neighbors: Neighbors[A])(target: A): List[List[A]] =
    DFS(start, neighbors).findAllPaths(target)
