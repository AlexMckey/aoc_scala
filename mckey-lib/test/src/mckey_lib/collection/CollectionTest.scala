package mckey_lib.collection

import mckey_lib.number.given
import scala.collection.parallel.CollectionConverters.*
import utest.*

object CollectionTest extends TestSuite:
  val tests = Tests {
    test("parallel sumMap and productMap") {
      val data = Vector(1, 2, 3, 4).par
      assert(data.sumMap(_ * 2) == 20)
      assert(data.productMap(identity) == 24)
    }

    test("minMap and maxMap") {
      val data = List("aa", "bbb", "c", "dddd")
      assert(data.minMap(_.length) == 1)
      assert(data.maxMap(_.length) == 4)
      assert(List.empty[Int].minMap(identity) == Int.MaxValue)
      assert(List.empty[Int].maxMap(identity) == Int.MinValue)
      assert(List(100L, 200L, 50L, 999L).minMap(identity) == 50L)
      assert(List(100L, 200L, 50L, 999L).maxMap(identity) == 999L)
    }

    test("sumMap and productMap") {
      assert(List(1, 2, 3, 4, 5).sumMap(_ * 2) == 30)
      assert(List.empty[Int].sumMap(identity) == 0)
      assert(List(2, 3, 4).productMap(identity) == 24)
      assert(List.empty[Int].productMap(identity) == 1)
      assert(List(10L, 20L, 30L).sumMap(identity) == 60L)
      assert(List(10L, 20L, 30L).productMap(identity) == 6000L)
    }

    test("rangeMap") {
      assert(List(3, 7, 1, 9, 2).rangeMap(identity) == (1, 9))
      assert(List(42).rangeMap(identity) == (42, 42))
      assert(List.empty[Int].rangeMap(identity) == (Int.MaxValue, Int.MinValue))
      assert(List("x", "abc", "mn").rangeMap(_.length) == (1, 3))
    }

    test("partial-function folds and collects") {
      assert(List(1, 2, 3, 4, 5).foldCollect(0) { case (acc, n) if n % 2 == 0 => acc + n } == 6)
      assert(List(1, 3, 5).foldCollect(42) { case (_, n) if n % 2 == 0 => 0 } == 42)
      assert(List(1, 2, 3, 4, 5).sumCollect { case n if n % 2 == 0 => n.toLong } == 6L)
      assert(List(1, 3, 5).sumCollect { case n if n % 2 == 0 => n.toLong } == 0L)
      assert(List(10, 5, 8, 3, 12).minCollect { case n if n > 7 => n } == 8)
      assert(List(1, 2, 3).minCollect { case n if n > 10 => n } == Int.MaxValue)
    }

    test("map builders") {
      assert(List("a", "bb", "ccc").mapToMap(s => s.head -> s.length) == Map('a' -> 1, 'b' -> 2, 'c' -> 3))
      assert(List.empty[Int].mapToMap(x => (x, x)) == Map.empty)
      assert(List(2, 3, 5).mapTo(x => x * x) == Map(2 -> 4, 3 -> 9, 5 -> 25))
      assert(List(2, 3, 2).mapTo(_ * 10)(2) == 20)
      assert(List(1, 2, 3, 4).collectToMap { case n if n % 2 == 0 => n -> (n * 10) } == Map(2 -> 20, 4 -> 40))
      assert(List(1, 3, 5).collectToMap { case n if n % 2 == 0 => n -> n }.isEmpty)
      assert(List("a" -> 10, "b" -> 20, "a" -> 5, "c" -> 30).sumToMap(identity) == Map("a" -> 15, "b" -> 20, "c" -> 30))
      assert(List(1, 2, 3, 1, 2).sumToMap(x => (x % 2, x)) == Map(0 -> 4, 1 -> 5))
    }

    test("bags, multimaps, and sets") {
      assert(List("a", "b", "a", "c", "b", "a").toBag == Map("a" -> 3, "b" -> 2, "c" -> 1))
      assert(List.empty[Int].toBag.isEmpty)
      assert(List(1, 2, 3, 4, 5).toBag.values.forall(_ == 1))

      val byParity = List(1, 2, 3, 4, 5, 6).collectToMultimap:
        case n if n % 2 == 0 => ("even", n)
        case n               => ("odd", n)
      assert(byParity("even") == Vector(2, 4, 6))
      assert(byParity("odd") == Vector(1, 3, 5))

      assert(List(3, 1, 2).collectToMultimap { case n => ("key", n) }("key") == Vector(3, 1, 2))
      assert(List("a" -> 1, "b" -> 2, "a" -> 3).toMultimap == Map("a" -> Vector(1, 3), "b" -> Vector(2)))
      assert(List(1 -> "x", 2 -> "y", 1 -> "z").toMultimap(1) == Vector("x", "z"))
      assert(List(1, 2, 3, 4, 5, 6).collectToSet { case n if n % 2 == 0 => n } == Set(2, 4, 6))
      assert(List(1, 2, 2, 3, 3, 3).collectToSet { case n if n > 0 => n } == Set(1, 2, 3))
      assert(List(1, 3, 5).collectToSet { case n if n % 2 == 0 => n }.isEmpty)
    }

    test("countA, lcm, and search helpers") {
      assert(List(1, 2, 1, 3, 1, 4).countA(1) == 3)
      assert(List("a", "b", "a", "c").countA("a") == 2)

      assert(List(4L, 6L).lcm == 12L)
      assert(List(7L, 11L).lcm == 77L)
      assert(List(15L).lcm == 15L)
      assert(List(1L, 10L, 100L).lcm == 100L)
      assert(List(0L, 5L).lcm == 0L)
      assert(List(0L, 0L).lcm == 0L)
      assert(List(Long.MinValue, 0L).lcm == 0L)
      assert(List(-4L, 6L).lcm == 12L)
      assertThrows[ArithmeticException](List(Long.MinValue, 1L).lcm)
      assertThrows[ArithmeticException](List(Long.MaxValue, Long.MaxValue - 1).lcm)

      assert(List(1, 3, 5, 7).fornone(_ % 2 == 0))
      assert(!List(1, 2, 3, 4).fornone(_ % 2 == 0))
      assert(List.empty[Int].fornone(_ => true))
      assert(List(1, 3, 5, 8, 9).findFirst(_ > 5) == 8)
      assertThrows[NoSuchElementException](List(1, 2, 3).findFirst(_ > 10))
      assert(List(1, 3, 5, 8, 9).findMap(n => Option.when(n > 5)(n * 10)) == 80)
      assertThrows[NoSuchElementException](List(1, 2, 3).findMap(n => Option.when(n > 10)(n)))
      assert(List(1, 3, 5, 8, 9).findMapOpt(n => Option.when(n > 5)(n * 10)) == Some(80))
      assert(List(1, 2, 3).findMapOpt(n => Option.when(n > 10)(n)).isEmpty)
    }

    test("shape-preserving collection combinators") {
      assert(List(1, 2, 3, 4, 5).takeTo(_ == 3) == List(1, 2, 3))
      assert(List(1, 2, 3).takeTo(_ > 10) == List(1, 2, 3))
      assert(List(1, 2, 3).takeTo(_ == 1) == List(1))
      assert(List(1, 2, 3, 4, 5).takeUntil(_ == 3) == List(1, 2))
      assert(List(1, 2, 3).takeUntil(_ > 10) == List(1, 2, 3))
      assert(List(1, 2, 3).takeUntil(_ == 1) == List.empty)

      assert(List(2, 3, 4).fproduct(x => x * x) == List(2 -> 4, 3 -> 9, 4 -> 16))
      assert(List.empty[Int].fproduct(identity).isEmpty)
      assert(Vector(1, 2, 3).fproduct(identity).isInstanceOf[Vector[?]])
      assert(List("a", "b", "c").strengthL(0) == List((0, "a"), (0, "b"), (0, "c")))
      assert(List("a", "b", "c").strengthR(1) == List(("a", 1), ("b", 1), ("c", 1)))
      assert(List.empty[Int].strengthL(42).isEmpty)
      assert(List.empty[Int].strengthR(42).isEmpty)
      assert(Vector(1, 2).strengthL("x").isInstanceOf[Vector[?]])
      assert(List(1, 2, 3, 4).as("x") == List("x", "x", "x", "x"))
      assert(List.empty[Int].as(42).isEmpty)
      assert(Vector(1, 2).as(true).isInstanceOf[Vector[?]])
    }

    test("String and Map adapters") {
      assert("Hello".asChars == Seq('H', 'e', 'l', 'l', 'o'))
      assert("".asChars.isEmpty)

      val bag = "abracadabra".asChars.toBag
      assert(bag('a') == 5)
      assert(bag('b') == 2)
      assert(bag('r') == 2)
      assert(bag('c') == 1)
      assert(bag('d') == 1)

      val pairs = Map("a" -> 1, "b" -> 2, "c" -> 3).asPairs.toSet
      assert(pairs == Set(("a", 1), ("b", 2), ("c", 3)))
      assert(Map.empty[String, Int].asPairs.isEmpty)
      assert(Map("x" -> 4L, "y" -> 6L, "z" -> 3L).asPairs.map(_._2).lcm == 12L)
    }

    test("method chains") {
      val bag = List("x", "y", "x", "z", "y", "x").toBag
      assert(bag.mapToMap((k, v) => (k, v * 10)) == Map("x" -> 30, "y" -> 20, "z" -> 10))
      assert(List(1, 2, 1, 3).strengthR("k").toMultimap == Map(1 -> Vector("k", "k"), 2 -> Vector("k"), 3 -> Vector("k")))
      assert(Vector(2, 3, 4).fproduct(x => x * x).toMap == Map(2 -> 4, 3 -> 9, 4 -> 16))
    }
  }
