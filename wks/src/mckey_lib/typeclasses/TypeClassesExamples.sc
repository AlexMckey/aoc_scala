import mckey_lib.typeclasses.*
import mckey_lib.typeclasses.given

val typeClassesExamples = {
  println("=== Monoids and syntax ===")

  println(s"Semigroup combination: ${10 |+| 20}")
  println(s"Default numeric sum: ${List(1, 2, 3, 4).suml}")
  println(s"Fold-map word lengths: ${List("Scala", "AoC").foldMap(_.length)}")
  println(s"Conditional list value: ${true ?? List("included")}")
  println(s"Conditional monoid zero: ${false ?? List("ignored")}")

  val left = Map("ore" -> 2, "clay" -> 1)
  val right = Map("ore" -> 3, "obsidian" -> 4)
  println(s"Map monoid combines duplicate values: ${left |+| right}")

  val tupleValues = List((1, List("a")), (2, List("b", "c")))
  println(s"Tuple monoid: ${tupleValues.suml}")

  {
    import Multiplication.given
    println(s"Explicit multiplication monoid: ${List(2, 3, 4).suml}")
  }

  println("\n=== Traverse and sequence ===")

  val parsedPair = ("12", "34").traverse(_.toIntOption)
  val failedPair = ("12", "oops").traverse(_.toIntOption)
  val sequenceInput: (Option[Int], Option[Int], Option[Int]) =
    (Some(1), Some(2), Some(3))
  val missingInput: (Option[Int], Option[Int], Option[Int]) =
    (Some(1), None, Some(3))
  val sequencedTriple = sequenceInput.sequence
  val missingTriple = missingInput.sequence

  println(s"Pair traversed through Option: $parsedPair")
  println(s"Failed Option traversal: $failedPair")
  println(s"Triple sequence: $sequencedTriple")
  println(s"Triple sequence with None: $missingTriple")

  type ErrorOr[A] = Either[String, A]
  def positive(value: Int): ErrorOr[Int] =
    Either.cond(value > 0, value, s"$value is not positive")

  val valid = (1, 2, 3).traverse[ErrorOr, Int](positive)
  val invalid = (1, -2, 3).traverse[ErrorOr, Int](positive)

  println(s"Either traversal: $valid")
  println(s"Either short-circuit: $invalid")
}
