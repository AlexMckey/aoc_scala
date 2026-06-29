import mckey_lib.collection.*

val mapBuildersExamples = {
  println("=== Maps ===")

  val words = List("one", "two", "three")
  println(s"Map to key-value pairs: ${words.mapToMap(word => word -> word.length)}")
  println(s"Keep original values as keys: ${words.mapTo(_.toUpperCase)}")
  val selectedWords = words.collectToMap:
    case word if word.startsWith("t") => word -> word.toUpperCase
  println(s"Collect selected pairs: $selectedWords")

  val inventory = List("apple" -> 5, "banana" -> 2, "apple" -> 3, "cherry" -> 10)
  println(s"Sum values by key: ${inventory.sumToMap(identity)}")

  println("\n=== Bags, multimaps, and sets ===")

  val labels = List("A", "B", "A", "C", "B", "A")
  println(s"Frequency bag: ${labels.toBag}")

  val bySign = List(-1, 2, -3, 4, 0).collectToMultimap:
    case value if value != 0 =>
      (if value > 0 then "positive" else "negative") -> value.abs
  println(s"Collected multimap: $bySign")

  val pairs = List("even" -> 2, "odd" -> 3, "even" -> 4, "odd" -> 5)
  println(s"Pairs to multimap: ${pairs.toMultimap}")

  val uniqueLengths = words.collectToSet:
    case word => word.length
  println(s"Unique word lengths: $uniqueLengths")

  println("\n=== String and Map adapters ===")

  println(s"Character bag: ${"radar".asChars.toBag}")
  println(s"Map exposed as pairs: ${Map("Alex" -> 100, "Bob" -> 150).asPairs.toList}")
}
