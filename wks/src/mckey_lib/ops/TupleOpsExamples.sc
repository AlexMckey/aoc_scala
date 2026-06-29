import mckey_lib.ops.TupleOps.*

val tupleOpsExamples = {
  val numbers: (Int, Int, Int, Int) = (1, 2, 3, 4)

  println("=== Homogeneous tuple operations ===")
  println(s"Map every value: ${numbers.map1(_ * 2)}")
  println(s"Fold through a collection: ${numbers.fold1(_.sum)}")
  println(s"Product: ${numbers.product}")
  println(s"Left fold: ${numbers.foldLeft(0)(_ + _)}")
  println(s"Reduce: ${numbers.reduce(_ + _)}")
  println(s"Formatted values: ${numbers.fold1(_.mkString(" + "))}")

  println("\n=== Heterogeneous tuple fold ===")

  val mixed = (1, "hello", 3.14)
  val formatted = mixed.fold:
    case (integer, text, decimal) => s"$integer-$text-$decimal"

  println(formatted)
}
