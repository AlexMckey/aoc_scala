package mckey_lib.traverse

import scala.collection.mutable

trait Search[A]:
  def start: A

  def search(goal: (A, Int) => Boolean): Option[(A, Int)]
  def traverse: Map[A, Int]
  def traverse(target: A): Map[A, Int]

  def search(goal: A => Boolean): Option[(A, Int)] =
    search((node, _) => goal(node))

  def search(target: A): Option[(A, Int)] =
    search(_ == target)

  def hasPathTo(target: A): Boolean =
    search(target).isDefined

  def distanceTo(target: A): Option[Int] =
    search(target).map(_._2)

trait PathSearch[A] extends Search[A]:
  def findPath(goal: A => Boolean): List[A]
  def findPathWithCost(goal: A => Boolean): List[(A, Int)]

  def findPath(target: A): List[A] =
    findPath(_ == target)

  def findPathWithCost(target: A): List[(A, Int)] =
    findPathWithCost(_ == target)

private[traverse] object Search:
  def reconstructPath[A](target: A, cameFrom: mutable.Map[A, A]): List[A] =
    var current = target
    var path = current :: Nil
    while cameFrom.contains(current) do
      current = cameFrom(current)
      path = current :: path
    path

  def withCosts[A](path: List[A], costs: collection.Map[A, Int]): List[(A, Int)] =
    path.map(node => node -> costs(node))
