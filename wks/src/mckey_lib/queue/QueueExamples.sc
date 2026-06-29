import mckey_lib.queue.*

import scala.collection.mutable

val queueExamples = {
val queue = mutable.Queue("A", "B", "C")
println(s"Destructive queue iteration: ${queue.obliterator.toList}")
println(s"Queue after iteration: $queue")

val firstMultipleOfSeven =
  Queue.unfoldOpt(1): n =>
    if n > 1 && n % 7 == 0 then Right(n)
    else Left(List(n + 2, n + 3))

println(s"First generated multiple of seven: $firstMultipleOfSeven")

val pathResult =
  Queue.unfoldPathOpt("Start"):
    case "Start" => Left(List("A", "B"))
    case "A"     => Left(List("Goal"))
    case "B"     => Left(List("C"))
    case "C"     => Left(List("Goal"))
    case "Goal"  => Right("found")
    case _       => Left(Nil)

println(s"Breadth-first result and path: $pathResult")

val visitOrder = mutable.ListBuffer.empty[Int]
Queue.unfoldU(1): n =>
  visitOrder += n
  if n < 4 then List(n * 2, n * 2 + 1) else Nil

println(s"Queue traversal order: ${visitOrder.toList}")
}
