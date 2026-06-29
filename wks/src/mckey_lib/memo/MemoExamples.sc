import mckey_lib.memo.*

import scala.concurrent.duration.*
import scala.concurrent.{Await, Future}
import scala.concurrent.ExecutionContext.Implicits.global

val memoExamples = {
  println("=== Recursive memoization with statistics ===")

  {
    given cache: Cache[Int, Long] = Cache.withStats[Int, Long]

    val fibonacci = Memo.recursive[Int, Long]: (n, recur) =>
      if n <= 0 then 0
      else if n == 1 then 1
      else recur(n - 1) + recur(n - 2)

    println(s"Fibonacci(50): ${fibonacci(50)}")
    println(s"Cache statistics: ${cache.stats}")
  }

  println("\n=== Bounded LRU cache ===")

  {
    given cache: Cache[String, Int] = Cache.lru[String, Int](maxSize = 2)
    val stringLength = Memo.function[String, Int](_.length)

    stringLength("apple")
    stringLength("banana")
    stringLength("kiwi")

    println(s"LRU size after three distinct keys: ${cache.size}")
    println(s"Apple after eviction: ${stringLength("apple")}")
    println(s"LRU size remains bounded: ${cache.size}")
  }

  println("\n=== Concurrent standard cache ===")

  {
    given cache: Cache[Int, Int] = Cache.empty[Int, Int]
    val square = Memo.function[Int, Int](n => n * n)
    val results = Await.result(
      Future.sequence((1 to 100).map(n => Future(square(n)))),
      5.seconds
    )

    println(s"Concurrent result sum: ${results.sum}")
    println(s"Concurrent cache size: ${cache.size}")
  }
}
