import mckey_lib.collection.IterableOps.*
import mckey_lib.collection.MapOps.*
import mckey_lib.collection.VectorOps.*

val specializedCollectionsExamples = {
  println("=== Iterable helpers ===")

  val values = List(1, 2, 3, 4)
  println(s"First two values: ${values.head2}")
  println(s"Non-overlapping pairs: ${values.pairs}")
  println(s"Sliding pairs: ${values.slidingPairs}")
  println(s"All unordered pairs: ${values.allPairs}")
  println(s"Cartesian product: ${List("A", "B").cross(List(1, 2))}")
  println(s"Counts by parity: ${values.groupCount(_ % 2)}")

  println("\n=== Iterator helpers ===")

  locally {
    import mckey_lib.collection.IteratorOps.*

    println(s"Unfolded values: ${unfoldIterator(1)(n => Option.when(n < 16)(n * 2)).toList}")
    println(s"Iterator sliding pairs: ${Iterator(1, 2, 3, 4).slidingPairs.toList}")
    println(s"Take through match: ${Iterator(1, 2, 3, 4).takeTo(_ == 3).toList}")
    println(s"Previous values: ${Iterator("a", "b", "c").zipWithPrev.toList}")
    println(s"Repeated sequence: ${Iterator.repeat(List("L", "R")).take(6).toList}")
  }

  println("\n=== Map helpers ===")

  val scores = Map("A" -> 10, "B" -> 20)
  println(s"Safe swap: ${scores.swap}")
  println(s"Swap rejected for duplicate values: ${Map("A" -> 1, "B" -> 1).swap}")
  println(s"Update existing key: ${scores.mapAt("A")(_ + 5)}")
  println(s"Add numeric value at key: ${scores.plusAt("A", 7)}")
  println(s"Append to vector value: ${Map("log" -> Vector("start")).append("log", "finish")}")
  println(s"Add and remove set members: ${Map("tags" -> Set("scala")).union("tags", "aoc").minus("tags", "scala")}")

  println("\n=== Vector helpers ===")

  val vector = Vector(1, 2, 3, 7, 8, 10)
  println(s"Safe indexing: ${vector.get(100)}")
  println(s"Splice: ${vector.splice(2, 2, 30, 40)}")
  println(s"Group consecutive values: ${vector.groupWhen((a, b) => b == a + 1)}")
  println(s"Split selected runs: ${vector.selectSplit(_ < 8)}")
  println(s"Map with accumulator: ${Vector(2, 3, 4).mapAcc(0)((sum, n) => (sum + n, sum + n))}")
  println(s"Repeat vector: ${Vector("A", "B") * 3}")

  val lines = Vector("alpha", "beta", "", "", "gamma", "", "delta", "epsilon")
  println(s"Non-empty chunks: ${lines.chunks}")
}
