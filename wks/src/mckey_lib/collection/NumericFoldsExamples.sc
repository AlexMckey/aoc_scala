import mckey_lib.collection.*
import scala.collection.parallel.CollectionConverters.*

val numericFoldsExamples = {
  val numbers = List(3, 1, 4, 1, 5, 9, 2, 6)

  println("=== Numeric folds ===")
  println(s"Minimum square: ${numbers.minMap(x => x * x)}")
  println(s"Maximum word length: ${List("apple", "banana", "kiwi").maxMap(_.length)}")
  println(s"Sum of doubled values: ${numbers.sumMap(_ * 2)}")
  println(s"Product of incremented values: ${List(1, 2, 3).productMap(_ + 1)}")
  println(s"Range: ${numbers.rangeMap(identity)}")

  val evenSum = numbers.foldCollect(0):
    case (acc, x) if x % 2 == 0 => acc + x
  println(s"Fold only even values: $evenSum")

  val sumAboveFive = numbers.sumCollect:
    case x if x > 5 => x
  println(s"Sum values above five: $sumAboveFive")

  val minimumEven = numbers.minCollect:
    case x if x % 2 == 0 => x
  println(s"Minimum even value: $minimumEven")

  val periods: List[Long] = List(12L, 15L, 20L)
  println(s"Least common multiple: ${periods.lcm}")
  println(s"Parallel sum-map: ${numbers.par.sumMap(_ * 2)}")
}
