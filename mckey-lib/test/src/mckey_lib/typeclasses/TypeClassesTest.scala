package mckey_lib.typeclasses

import utest.*

object TypeClassesTest extends TestSuite:
  val tests = Tests {
    // ======================================================================
    // БАЗОВЫЕ МОНОИДЫ
    // ======================================================================
    test("Monoid.apply — создаёт пользовательский моноид") {
      val maxMonoid = Monoid(Int.MinValue, _.max(_))

      assert(maxMonoid.zero == Int.MinValue)
      assert(maxMonoid.combine(10, 3) == 10)
      assert(maxMonoid.combine(-5, -2) == -2)
    }

    test("Numeric monoid — по умолчанию складывает числа") {
      val intMonoid = summon[Monoid[Int]]
      val longMonoid = summon[Monoid[Long]]

      assert(intMonoid.zero == 0)
      assert(intMonoid.combine(2, 5) == 7)
      assert(longMonoid.zero == 0L)
      assert(longMonoid.combine(2L, 5L) == 7L)
    }

    test("Multiplication — явно включает моноид умножения") {
      import Multiplication.given

      val productMonoid = summon[Monoid[Int]]

      assert(productMonoid.zero == 1)
      assert(productMonoid.combine(6, 7) == 42)
    }

    test("ListMonoid и SetMonoid — объединяют коллекции") {
      val listMonoid = summon[Monoid[List[Int]]]
      val setMonoid = summon[Monoid[Set[String]]]

      assert(listMonoid.zero == Nil)
      assert(listMonoid.combine(List(1, 2), List(3, 4)) == List(1, 2, 3, 4))
      assert(setMonoid.zero == Set.empty[String])
      assert(setMonoid.combine(Set("a", "b"), Set("b", "c")) == Set("a", "b", "c"))
    }

    // ======================================================================
    // СОСТАВНЫЕ МОНОИДЫ
    // ======================================================================
    test("MapMonoid — объединяет значения по ключам через Semigroup") {
      val left = Map("ore" -> 3, "clay" -> 2)
      val right = Map("ore" -> 4, "obsidian" -> 1)

      val combined = summon[Monoid[Map[String, Int]]].combine(left, right)

      assert(combined == Map("ore" -> 7, "clay" -> 2, "obsidian" -> 1))
    }

    test("MapMonoid — пустая карта является нейтральным элементом") {
      val resources = Map("ore" -> 3, "clay" -> 2)
      val monoid = summon[Monoid[Map[String, Int]]]

      assert(monoid.zero == Map.empty[String, Int])
      assert(monoid.combine(monoid.zero, resources) == resources)
      assert(monoid.combine(resources, monoid.zero) == resources)
    }

    test("Tuple2Monoid — комбинирует оба компонента независимо") {
      val tupleMonoid = summon[Monoid[(Int, List[String])]]

      assert(tupleMonoid.zero == (0, Nil))
      assert(tupleMonoid.combine((2, List("a")), (3, List("b", "c"))) == (5, List("a", "b", "c")))
    }

    test("Tuple2Monoid — работает с вложенными Map") {
      val left = (2, Map("ore" -> 3))
      val right = (5, Map("ore" -> 4, "clay" -> 1))

      val combined = left |+| right

      assert(combined == (7, Map("ore" -> 7, "clay" -> 1)))
    }

    test("TripleTraverse traverse collects Option") {
      val result = (1, 2, 3).traverse(n => Option.when(n > 0)(n * 10))

      assert(result == Some((10, 20, 30)))
      assert((1, -2, 3).traverse(n => Option.when(n > 0)(n * 10)).isEmpty)
    }

    test("TripleTraverse sequence collects Either") {
      val success = (Right(1): Either[String, Int], Right(2): Either[String, Int], Right(3): Either[String, Int]).sequence
      val failure = (Right(1): Either[String, Int], Left("bad"): Either[String, Int], Right(3): Either[String, Int]).sequence

      assert(success == Right((1, 2, 3)))
      assert(failure == Left("bad"))
    }

    // ======================================================================
    // DSL И EXTENSIONS
    // ======================================================================
    test("|+| — использует Semigroup из контекста") {
      assert((2 |+| 5) == 7)
      assert((List(1, 2) |+| List(3)) == List(1, 2, 3))
      assert((Map("a" -> 1) |+| Map("a" -> 2, "b" -> 3)) == Map("a" -> 3, "b" -> 3))
    }

    test("?? — возвращает значение для true и zero для false") {
      assert(true.??(List(1, 2, 3)) == List(1, 2, 3))
      assert(false.??(List(1, 2, 3)) == Nil)
      assert(true.??(5) == 5)
      assert(false.??(5) == 0)
    }

    test("?? — не вычисляет значение для false") {
      var evaluated = false

      val result = false.?? {
        evaluated = true
        List(1, 2, 3)
      }

      assert(result == Nil)
      assert(!evaluated)
    }

    test("suml — сворачивает коллекцию через моноид") {
      assert(List(1, 2, 3, 4).suml == 10)
      assert(List.empty[Int].suml == 0)
      assert(List(List(1), List(2, 3), List(4)).suml == List(1, 2, 3, 4))
    }

    test("foldMap — мапит элементы и суммирует результат за один проход") {
      val words = List("scala", "is", "fun")

      val totalLength = words.foldMap(_.length)
      val stats = words.foldMap(word => (1, word.length))

      assert(totalLength == 10)
      assert(stats == (3, 10))
    }

    test("foldMap — собирает Map-сводку") {
      val words = List("scala", "spark", "kotlin")

      val byFirstLetter = words.foldMap { word =>
        Map(word.head -> 1)
      }

      assert(byFirstLetter == Map('s' -> 2, 'k' -> 1))
    }
  }
end TypeClassesTest
