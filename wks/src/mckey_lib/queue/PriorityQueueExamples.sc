import mckey_lib.queue.*

import scala.collection.mutable

val priorityQueueExamples = {
case class State(name: String)

given Priority[State, String, Int] =
  Priority.least[State, Int, String](_.name)

val cheapest =
  PriorityQueue.dijkstra(State("Start")): state =>
    state.name match
      case "Start" => Left(List(State("A") -> 5, State("B") -> 2))
      case "B"     => Left(List(State("A") -> 1, State("Goal") -> 10))
      case "A"     => Left(List(State("Goal") -> 2))
      case "Goal"  => Right("arrived")
      case _       => Left(Nil)

println(s"Dijkstra-style result and cost: $cheapest")

val valueOnly =
  PriorityQueue.unfoldOpt(State("Start")): state =>
    if state.name == "Goal" then Right(state.name)
    else if state.name == "Start" then Left(List(State("Goal") -> 3))
    else Left(Nil)

println(s"Compatibility API without returned cost: $valueOnly")

val maxFirst = mutable.PriorityQueue(3, 1, 4, 2)
println(s"Priority order: ${maxFirst.obliterator.toList}")

val processed = mutable.ListBuffer.empty[Int]
PriorityQueue.unfoldU(List(2, 5)): n =>
  processed += n
  if n > 0 then List(n - 1) else Nil

println(s"Generic priority traversal: ${processed.toList}")
}
