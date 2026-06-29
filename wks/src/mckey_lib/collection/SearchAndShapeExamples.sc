import mckey_lib.collection.*

val searchAndShapeExamples = {
  println("=== Search helpers ===")

  val numbers = List(3, 1, 4, 1, 5, 9, 2, 6)
  val items = List("user_123", "admin_999", "guest_000")

  println(s"No negative values: ${numbers.fornone(_ < 0)}")
  println(s"First value above five: ${numbers.findFirst(_ > 5)}")
  println(s"First mapped admin id: ${items.findMap(s => Option.when(s.startsWith("admin"))(s.drop(6)))}")
  println(s"Missing mapped value: ${items.findMapOpt(s => Option.when(s.startsWith("root"))(s))}")

  println("\n=== Shape-preserving operations ===")

  val sample = List(1, 2, 3, 4, 5)
  println(s"Take through the matching value: ${sample.takeTo(_ == 3)}")
  println(s"Take before the matching value: ${sample.takeUntil(_ == 4)}")
  println(s"Attach a computed value: ${List(2, 3, 4).fproduct(x => x * x)}")
  println(s"Attach a value on the left: ${sample.take(3).strengthL("ID")}")
  println(s"Attach a value on the right: ${sample.take(3).strengthR(true)}")
  println(s"Replace every value: ${List("a", "b", "c").as(1)}")
}
