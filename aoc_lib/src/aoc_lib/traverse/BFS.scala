package aoc_lib.traverse

import aoc_lib.Neighbors
import scala.annotation.tailrec
import scala.collection.mutable

case class BFS[A](start: A, neighbors: Neighbors[A]):

  private val visited   = mutable.Map.empty[A, Int]
  private val toVisit   = mutable.Queue.empty[(A, Int)]
  private val cameFrom  = mutable.Map.empty[A, A]

  private def run(onlyToTarget: Boolean = true,
                  goal: (A, Int) => Boolean = (a: A, i: Int) => false): Option[(A, Int)] =

    visited(start) = 0
    toVisit.enqueue(start -> 0)

    while toVisit.nonEmpty do
      val (current, dist) = toVisit.dequeue()
      if onlyToTarget && goal(current, dist) then return Some(current -> dist)

      for neighbor <- neighbors(current) do
        if !visited.contains(neighbor) then
          visited(neighbor) = dist + 1
          cameFrom(neighbor) = current
          toVisit.enqueue(neighbor -> (dist + 1))

    None
  end run

  def search(goal: (A, Int) => Boolean): Option[(A, Int)] = run(true, goal)
  def search(goal: A => Boolean): Option[(A, Int)] = search((t, _) => goal(t))
  def search(goal: A): Option[(A, Int)] = search(_ == goal)

  def traverse: Map[A, Int] =
    run(false)
    visited.toMap

  def traverse(target: A): Map[A, Int] =
    run(true, (t, _) => t == target)
    visited.toMap

  def traverseWithCount: Map[A, Int] =
    val visitedCnt: mutable.Map[A, Int] = mutable.Map.empty.withDefaultValue(0)
    val toVisitQueue: mutable.Queue[A]  = mutable.Queue.empty
    val loopTracker = mutable.Set.empty[A]

    toVisitQueue.enqueue(start)
    loopTracker.add(start)

    while toVisitQueue.nonEmpty do
      val node = toVisitQueue.dequeue()
      visitedCnt(node) += 1
      for n <- neighbors(node) do
        if !loopTracker.contains(n) then
          loopTracker.add(n)
          toVisitQueue.enqueue(n)
    end while
    visitedCnt.toMap
  end traverseWithCount

  def floodFill: Set[A] =
    run(false)
    visited.keys.toSet

  private def generatePath(fromOption: Option[A]): List[A] =
    Iterator.unfold(fromOption){ fo => fo.map(from => from -> cameFrom.get(from)) }.toList

  import scala.util.chaining.scalaUtilChainingOps

  def findPath(goal: A => Boolean): List[A] =
    val res = run(true, (t, _) => goal(t))
    res.map(_._1).pipe(generatePath)

  def findPath(target: A): List[A] = findPath(_ == target)

  def findPathWithCost(goal: A => Boolean): List[(A, Int)] =
    val res = run(true, (t, _) => goal(t))
    res.map(_._1).pipe(generatePath).map(node => node -> visited(node))

  def findPathWithCost(target: A): List[(A, Int)] = findPathWithCost(_ == target)

end BFS

object BFS:
  def components[A](starts: Set[A])(ns: Neighbors[A]): List[Set[A]] =
    @tailrec
    def rec(nodes: Set[A], acc: List[Set[A]] = List.empty): List[Set[A]] =
      if nodes.isEmpty then acc
      else
        val node  = nodes.head
        val group = BFS(node, ns).floodFill
        val rest  = nodes -- group
        rec(rest, group +: acc)
    end rec
    rec(starts)
  end components
