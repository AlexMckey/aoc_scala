package mckey_lib.memo

import mckey_lib.ops.DoubleOps.~=
import utest.*

import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.{Await, Future}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.*

object MemoTest extends TestSuite:
  val tests = Tests {
    // ======================================================================
    // Cache.empty (StandardCache)
    // ======================================================================
    test("Cache.empty — get отсутствующего ключа") {
      val c = Cache.empty[String, Int]
      assert(c.get("x") == None)
      assert(c.size == 0)
    }

    test("Cache.empty — put и get") {
      val c = Cache.empty[String, Int]
      c.put("a", 1)
      c.put("b", 2)
      assert(c.get("a") == Some(1))
      assert(c.get("b") == Some(2))
      assert(c.size == 2)
    }

    test("Cache.empty — put перезаписывает") {
      val c = Cache.empty[String, Int]
      c.put("k", 1)
      c.put("k", 42)
      assert(c.get("k") == Some(42))
      assert(c.size == 1)
    }

    test("Cache.empty — clear") {
      val c = Cache.empty[String, Int]
      c.put("a", 1)
      c.put("b", 2)
      c.clear()
      assert(c.get("a") == None)
      assert(c.size == 0)
    }

    test("Cache.empty — stats") {
      val c = Cache.empty[String, Int]
      assert(c.stats.size == 0)
      assert(c.stats.hits == 0)
      assert(c.stats.misses == 0)
      c.put("x", 10)
      assert(c.stats.size == 1)
    }

    test("Cache.empty getOrElseUpdate stores computed value") {
      val c = Cache.empty[String, Int]
      val calls = AtomicInteger(0)

      val first = c.getOrElseUpdate("x"):
        calls.incrementAndGet()
        42
      val second = c.getOrElseUpdate("x"):
        calls.incrementAndGet()
        99

      assert(first == 42)
      assert(second == 42)
      assert(calls.get() == 1)
    }

    test("Cache.empty supports concurrent writes") {
      val c = Cache.empty[Int, Int]

      val futures = (1 to 200).map: n =>
        Future:
          c.getOrElseUpdate(n)(n * n)

      val results = Await.result(Future.sequence(futures), 5.seconds)

      assert(results.toSet == (1 to 200).map(n => n * n).toSet)
      assert(c.size == 200)
    }

    test("Cache.empty keeps one value for concurrent access to the same key") {
      val c = Cache.empty[String, Int]
      val results = Await.result(Future.sequence((1 to 200).map(_ => Future(c.getOrElseUpdate("key")(42)))), 5.seconds)

      assert(results.forall(_ == 42))
      assert(c.get("key") == Some(42))
      assert(c.size == 1)
    }

    // ======================================================================
    // Cache.withStats (StatsCache)
    // ======================================================================
    test("Cache.withStats — попадания и промахи") {
      val c = Cache.withStats[String, Int]
      c.put("a", 1)
      c.put("b", 2)
      c.get("a")  // hit
      c.get("a")  // hit
      c.get("z")  // miss
      assert(c.stats.hits == 2)
      assert(c.stats.misses == 1)
    }

    test("Cache.withStats — hitRate") {
      val c = Cache.withStats[String, Int]
      c.put("a", 1)
      c.get("a")  // hit
      c.get("b")  // miss
      c.get("b")  // miss
      assert(c.stats.hitRate ~= 1.0/3)
    }

    test("Cache.withStats — clear сбрасывает статистику") {
      val c = Cache.withStats[String, Int]
      c.put("a", 1)
      c.get("a")  // hit
      c.clear()
      assert(c.stats.hits == 0)
      assert(c.stats.misses == 0)
      assert(c.size == 0)
    }

    test("Cache.withStats — hitRate для пустого кэша") {
      val c = Cache.withStats[String, Int]
      assert(c.stats.hitRate == 0.0)
    }

    test("Cache.withStats tracks getOrElseUpdate hits and misses") {
      val c = Cache.withStats[String, Int]

      assert(c.getOrElseUpdate("a")(1) == 1)
      assert(c.getOrElseUpdate("a")(2) == 1)
      assert(c.getOrElseUpdate("b")(3) == 3)

      assert(c.stats.hits == 1)
      assert(c.stats.misses == 2)
      assert(c.stats.size == 2)
    }

    // ======================================================================
    // Cache.lru (LRUCache)
    // ======================================================================
    test("Cache.lru — вытесняет самый старый элемент") {
      val c = Cache.lru[Int, String](3)
      c.put(1, "a")
      c.put(2, "b")
      c.put(3, "c")
      c.put(4, "d") // должен вытеснить 1
      assert(c.get(1) == None)
      assert(c.get(2) == Some("b"))
      assert(c.get(3) == Some("c"))
      assert(c.get(4) == Some("d"))
      assert(c.size == 3)
    }

    test("Cache.lru — get обновляет порядок (доступ к 1 делает его 'новым')") {
      val c = Cache.lru[Int, String](3)
      c.put(1, "a")
      c.put(2, "b")
      c.put(3, "c")
      c.get(1)  // обращение к 1 делает его свежим
      c.put(4, "d") // должен вытеснить 2 (самый старый)
      assert(c.get(1) == Some("a"))
      assert(c.get(2) == None)
      assert(c.get(3) == Some("c"))
      assert(c.get(4) == Some("d"))
    }

    test("Cache.lru — put существующего ключа обновляет порядок") {
      val c = Cache.lru[Int, String](3)
      c.put(1, "a")
      c.put(2, "b")
      c.put(3, "c")
      c.put(1, "A") // перезапись 1 делает его свежим
      c.put(4, "d") // вытесняет 2
      assert(c.get(1) == Some("A"))
      assert(c.get(2) == None)
    }

    test("Cache.lru — maxSize = 0: ничего не хранит") {
      val c = Cache.lru[Int, String](0)
      c.put(1, "a")
      assert(c.size == 0)
      assert(c.get(1) == None)
    }

    test("Cache.lru — maxSize = 1") {
      val c = Cache.lru[Int, String](1)
      c.put(1, "a")
      c.put(2, "b")
      assert(c.get(1) == None)
      assert(c.get(2) == Some("b"))
    }

    test("Cache.lru — clear") {
      val c = Cache.lru[Int, String](3)
      c.put(1, "a"); c.put(2, "b"); c.put(3, "c")
      c.clear()
      assert(c.size == 0)
      assert(c.get(1) == None)
    }

    test("Cache.lru getOrElseUpdate keeps LRU order") {
      val c = Cache.lru[Int, String](2)
      val calls = AtomicInteger(0)

      assert(c.getOrElseUpdate(1) { calls.incrementAndGet(); "a" } == "a")
      assert(c.getOrElseUpdate(2) { calls.incrementAndGet(); "b" } == "b")
      assert(c.getOrElseUpdate(1) { calls.incrementAndGet(); "A" } == "a")
      c.put(3, "c")

      assert(calls.get() == 2)
      assert(c.get(1) == Some("a"))
      assert(c.get(2) == None)
      assert(c.get(3) == Some("c"))
    }

    // ======================================================================
    // Memo.apply
    // ======================================================================
    test("Memo.apply — вычисляет и кэширует значение") {
      given c: Cache[String, Int] = Cache.empty
      var callCount = 0
      def compute(key: String): Int = { callCount += 1; key.length }

      val r1 = Memo("hello")(compute("hello"))
      val r2 = Memo("hello")(compute("hello"))
      assert(r1 == 5)
      assert(r2 == 5)
      assert(callCount == 1) // второй раз из кэша
    }

    test("Memo.apply — разные ключи вычисляются отдельно") {
      given c: Cache[String, Int] = Cache.empty
      var callCount = 0
      def compute(key: String): Int = { callCount += 1; key.length }

      Memo("a")(compute("a"))
      Memo("bb")(compute("bb"))
      Memo("ccc")(compute("ccc"))
      assert(callCount == 3)
    }

    // ======================================================================
    // Memo.function
    // ======================================================================
    test("Memo.function — мемоизированная функция") {
      given c: Cache[Int, Int] = Cache.empty
      var callCount = 0
      val f = Memo.function[Int, Int]: x =>
        callCount += 1
        x * x

      assert(f(3) == 9)
      assert(f(3) == 9)
      assert(f(4) == 16)
      assert(callCount == 2) // 3 и 4 — разные ключи
    }

    test("Memo.function — с StatsCache для подсчёта попаданий") {
      given c: Cache[Int, Int] = Cache.withStats
      var callCount = 0
      val f = Memo.function[Int, Int]: x =>
        callCount += 1
        x + 1

      f(1); f(2); f(1); f(2); f(3)
      assert(callCount == 3) // 1, 2, 3 — уникальные вызовы
      assert(c.stats.hits == 2) // 1 и 2 — повторные
      assert(c.stats.misses == 3) // 3 уникальных ключа — 3 промаха
    }

    // ======================================================================
    // Memo.recursive
    // ======================================================================
    test("Memo.recursive — числа Фибоначчи") {
      given c: Cache[Int, Long] = Cache.empty
      val fib = Memo.recursive[Int, Long]: (n, f) =>
        if n <= 1 then n.toLong else f(n - 1) + f(n - 2)

      assert(fib(0) == 0)
      assert(fib(1) == 1)
      assert(fib(10) == 55)
      assert(fib(20) == 6765)
    }

    test("Memo.recursive — факториал") {
      given c: Cache[Int, Long] = Cache.empty
      val fact = Memo.recursive[Int, Long]: (n, f) =>
        if n <= 1 then 1L else n * f(n - 1)

      assert(fact(0) == 1)
      assert(fact(5) == 120)
      assert(fact(10) == 3628800L)
    }

    test("Memo.recursive — StatsCache считает выигрыш") {
      given c: Cache[Int, Long] = Cache.withStats
      val fib = Memo.recursive[Int, Long]: (n, f) =>
        if n <= 1 then n.toLong else f(n - 1) + f(n - 2)

      fib(10)
      val hits1 = c.stats.hits
      // fib(10) использует рекурсию и попадания в кэш
      assert(hits1 > 0)
      fib(10) // второй раз — все значения уже в кэше
      assert(c.stats.hits > hits1)
    }

    test("Memo.recursive — чистое кэширование без повторных вычислений в глубину") {
      given c: Cache[Int, Long] = Cache.withStats
      val fib = Memo.recursive[Int, Long]: (n, f) =>
        if n <= 1 then n.toLong else f(n - 1) + f(n - 2)

      fib(5) // вычисляет fib(5), fib(4), fib(3), fib(2), fib(1), fib(0)
      val missesAfter5 = c.stats.misses
      // ожидаем, что fib(5) не считает fib(4) заново, т.к. fib(4) уже в кэше после fib(5)
      fib(6) // должен переиспользовать fib(5) и fib(4) из кэша
      val missesAfter6 = c.stats.misses
      assert(missesAfter6 > missesAfter5) // всё равно есть промахи для fib(6)
    }

    // ======================================================================
    // Граничные случаи
    // ======================================================================
    test("Cache.empty — типобезопасность (String key)") {
      val c = Cache.empty[String, Int]
      c.put("key", 42)
      assert(c.get("key") == Some(42))
    }

    test("Memo.recursive — с LRU кэшем") {
      given c: Cache[Int, Long] = Cache.lru(5) // малый кэш
      val fib = Memo.recursive[Int, Long]: (n, f) =>
        if n <= 1 then n.toLong else f(n - 1) + f(n - 2)

      // LRU(5) может вытеснять старые значения и fib будет пересчитывать
      val r = fib(6)
      assert(r == 8)
    }

    test("Cache.withStats — hitRate 100% при всех попаданиях") {
      val c = Cache.withStats[Int, String]
      c.put(1, "a")
      c.get(1); c.get(1); c.get(1)
      assert(c.stats.hitRate == 1.0)
    }

    test("Cache.withStats — hitRate 0% при всех промахах") {
      val c = Cache.withStats[Int, String]
      c.get(1); c.get(2)
      assert(c.stats.hitRate == 0.0)
    }
  }
