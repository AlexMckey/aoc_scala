package aoc_lib.traverse

import aoc_lib.NeighborsWithCost
import scala.annotation.tailrec
import scala.collection.mutable

case class Dijkstra[A](start: A, neighbors: NeighborsWithCost[A]):

  private val bestCost  = mutable.Map[A, Int](start -> 0)
  private val toVisit   = mutable.PriorityQueue((0, start))(using Ordering.by(-_._1))
  private val cameFrom  = mutable.Map.empty[A, A]

  def run(onlyToTarget: Boolean = true, goal: (A, Int) => Boolean): Option[(A, Int)] =
    while toVisit.nonEmpty do
      val (dist, current) = toVisit.dequeue()

      // Наша оптимизация: заменяет mutable.Set и спасает от дубликатов
      if dist <= bestCost.getOrElse(current, Int.MaxValue) then
        if onlyToTarget && goal(current, dist) then return Some(current -> dist)

        for (neighbor, cost) <- neighbors(current) do
          val newDist = dist + cost
          if newDist < bestCost.getOrElse(neighbor, Int.MaxValue) then
            bestCost(neighbor) = newDist
            cameFrom(neighbor) = current
            toVisit.enqueue(newDist -> neighbor)
    None
  end run

  @tailrec
  private def generatePath(from: A, cameFrom: mutable.Map[A, A], acc: List[A] = List.empty): List[A] =
    cameFrom.get(from) match
      case Some(next) => generatePath(next, cameFrom, from +: acc)
      case None       => from +: acc

  def search(goal: (A, Int) => Boolean): Option[(A, Int)] = run(true, goal)
  def search(goal: A => Boolean): Option[(A, Int)] = search((t, _) => goal(t))
  def search(target: A): Option[(A, Int)] = search(_ == target)

  def findPath(goal: (A, Int) => Boolean): List[(A, Int)] =
    val res = run(true, goal)
    if res.isEmpty then List.empty
    else generatePath(res.get._1, cameFrom).map(a => a -> bestCost(a))

  def findPath(goal: A => Boolean): List[(A, Int)] = findPath((t, _) => goal(t))
  def findPath(target: A): List[(A, Int)] = findPath(_ == target)

  def traverse(target: A): Map[A, Int] =
    run(true, (t, _) => t == target)
    bestCost.toMap

  def traverse: Map[A, Int] =
    run(false, (_, _) => false)
    bestCost.toMap

end Dijkstra
