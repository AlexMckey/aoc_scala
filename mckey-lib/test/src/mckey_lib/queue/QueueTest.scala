package mckey_lib.queue

import utest.*

object QueueTest extends TestSuite:
  val tests = Tests {
    test("Priority.least preserves dedup, Numeric, and Ordering") {
      val P = Priority.least[String, Int, String](identity)

      assert(P.dedup("abc") == Some("abc"))
      assert(P.costNumeric.plus(2, 3) == 5)
      assert(P.costOrdering.lt(1, 2))
    }

    test("PriorityQueue.dijkstraOpt returns the minimum total cost") {

      given Priority[String, String, Int] =
        Priority.least[String, Int, String](identity)

      val result =
        PriorityQueue.dijkstraOpt[String, String, String, Int]("A") {

          case "Goal" =>
            Right("done")

          case "A" =>
            Left(Seq(
              "B" -> 10,
              "C" -> 1
            ))

          case "C" =>
            Left(Seq(
              "B" -> 1
            ))

          case "B" =>
            Left(Seq(
              "Goal" -> 1
            ))

          case _ =>
            Left(Seq.empty)
        }

      assert(result == Some("done" -> 3))
    }

    test("PriorityQueue.unfoldOpt processes the lowest total cost first") {

      given Priority[String, String, Int] =
        Priority.least[String, Int, String](identity)

      val processed = collection.mutable.ListBuffer.empty[String]

      PriorityQueue.unfoldOpt[String, Unit, String, Int]("A") {

        case "A" =>
          processed += "A"
          Left(
            Seq(
              "C" -> 100,
              "B" -> 1
            )
          )

        case node =>
          processed += node
          Right(())
      }

      assert(processed.toList == List("A", "B"))
    }

    test("PriorityQueue.unfoldOpt keeps the best cost per dedup key") {

      given Priority[Int, Int, Int] =
        Priority.least[Int, Int, Int](identity)

      val visits = collection.mutable.Map.empty[Int, Int]
        .withDefaultValue(0)

      PriorityQueue.unfoldOpt[Int, Unit, Int, Int](3) { n =>

        visits(n) += 1

        if n == 0 then Right(())
        else Left(
          Seq(
            (n - 1) -> 1,
            (n - 1) -> 5
          )
        )
      }

      assert(visits(2) == 1)
      assert(visits(1) == 1)
      assert(visits(0) == 1)
    }

    test("PriorityQueue.unfoldOpt returns None when no result is produced") {

      given Priority[Int, Int, Int] =
        Priority.least[Int, Int, Int](identity)

      val result =
        PriorityQueue.unfoldOpt[Int, Int, Int, Int](1) { n =>
          if n > 0 then Left(Seq((n - 1) -> 1))
          else Left(Seq.empty)
        }

      assert(result.isEmpty)
    }

    test("PriorityQueue.unfoldOpt accepts the start node as the result") {

      given Priority[Int, Int, Int] =
        Priority.least[Int, Int, Int](identity)

      val result =
        PriorityQueue.unfoldOpt[Int, Int, Int, Int](0) { n =>
          if n == 0 then Right(42)
          else Left(Seq.empty)
        }

      assert(result == Some(42))
    }

    test("PriorityQueue.unfoldOpt ignores stale queue entries") {

      given Priority[String, String, Int] =
        Priority.least[String, Int, String](identity)

      val visited = collection.mutable.ListBuffer.empty[String]

      PriorityQueue.unfoldOpt[String, Unit, String, Int]("A") {

        case "A" =>
          visited += "A"
          Left(Seq(
            "B" -> 100,
            "C" -> 1
          ))

        case "C" =>
          visited += "C"
          Left(Seq(
            "B" -> 1
          ))

        case "B" =>
          visited += "B"
          Right(())

        case _ =>
          Right(())
      }

      assert(visited.count(_ == "B") == 1)
    }

    test("PriorityQueue.unfoldOpt works without deduplication") {

      given Priority[Int, Nothing, Int] with
        val costNumeric = summon[Numeric[Int]]
        val costOrdering = summon[Ordering[Int]]

        def dedup(a: Int) = None

      var cnt = 0

      PriorityQueue.unfoldOpt[Int, Unit, Nothing, Int](3) { n =>
        cnt += 1

        if n == 0 then Right(())
        else Left(Seq(
          (n - 1) -> 1,
          (n - 1) -> 1
        ))
      }

      assert(cnt > 3)
    }

    test("PriorityQueue.unfoldOpt works with Long costs") {

      given Priority[Int, Int, Long] =
        Priority.least[Int, Long, Int](identity)

      val result =
        PriorityQueue.unfoldOpt[Int, String, Int, Long](0) { n =>
          if n == 3 then Right("ok")
          else Left(Seq((n + 1) -> 1L))
        }

      assert(result.contains("ok"))
    }

    test("PriorityQueue.dijkstraOpt rejects negative edge costs") {
      given Priority[String, String, Int] =
        Priority.least[String, Int, String](identity)

      assertThrows[IllegalArgumentException]:
        PriorityQueue.dijkstraOpt[String, Unit, String, Int]("Start"):
          case "Start" => Left(Seq("Goal" -> -1))
          case _       => Right(())
    }

    test("PriorityQueue.dijkstraOpt skips overflowing Int branches") {
      given Priority[String, String, Int] =
        Priority.least[String, Int, String](identity)

      val result = PriorityQueue.dijkstraOpt[String, String, String, Int]("Start"):
        case "Start"    => Left(Seq("Overflow" -> 10, "Goal" -> 20))
        case "Overflow" => Left(Seq("Beyond" -> Int.MaxValue))
        case "Goal"     => Right("done")
        case _          => Left(Nil)

      assert(result == Some("done" -> 20))
    }

    test("PriorityQueue.dijkstraOpt skips overflowing Long branches") {
      given Priority[String, String, Long] =
        Priority.least[String, Long, String](identity)

      val result = PriorityQueue.dijkstraOpt[String, String, String, Long]("Start"):
        case "Start"    => Left(Seq("Overflow" -> 10L, "Goal" -> 20L))
        case "Overflow" => Left(Seq("Beyond" -> Long.MaxValue))
        case "Goal"     => Right("done")
        case _          => Left(Nil)

      assert(result == Some("done" -> 20L))
    }

    test("Queue.unfold accepts any Iterable of next nodes") {
      val result =
        Queue.unfold(0): n =>
          if n == 2 then Right(n)
          else Left(Set(n + 1))

      assert(result == 2)
    }

    test("Queue.unfoldPath reconstructs a branched path") {

      val (value, path) =
        Queue.unfoldPath(1) { n =>
          if n == 6 then Right("done")
          else Left(
            if n == 1 then Seq(2, 3)
            else if n == 3 then Seq(6)
            else Seq.empty
          )
        }

      assert(value == "done")
      assert(path == List(1, 3, 6))
    }

    test("Queue.unfoldPathOpt handles a cycle") {

      val result =
        Queue.unfoldPathOpt(1) { n =>
          if n == 5 then Right("ok")
          else Left(
            if n < 5 then Seq(n + 1, n)
            else Seq.empty
          )
        }

      assert(result.exists(_._1 == "ok"))
    }

    test("Queue.unfoldPathOpt terminates on an unreachable cycle") {
      var visits = 0
      val result =
        Queue.unfoldPathOpt(1) { n =>
          visits += 1
          Left(if n == 1 then Seq(2) else Seq(1))
        }

      assert(result.isEmpty)
      assert(visits == 2)
    }

    test("Priority.least works with Double costs") {

      val P =
        Priority.least[String, Double, String](identity)

      assert(P.costNumeric.plus(1.5, 2.5) == 4.0)
    }

    test("PriorityQueue.dijkstraOpt supports exact custom numeric costs") {
      given Priority[String, String, BigInt] =
        Priority.least[String, BigInt, String](identity)

      val result = PriorityQueue.dijkstraOpt[String, String, String, BigInt]("Start"):
        case "Start" => Left(Seq("Slow" -> BigInt(10), "Fast" -> BigInt(1)))
        case "Fast"  => Left(Seq("Goal" -> BigInt(2)))
        case "Slow"  => Left(Seq("Goal" -> BigInt(1)))
        case "Goal"  => Right("done")
        case _        => Left(Nil)

      assert(result == Some("done" -> BigInt(3)))
    }

    test("PriorityQueue.dijkstraOpt computes a shortest path without external cost state") {

      given Priority[String, String, Int] =
        Priority.least[String, Int, String](identity)

      val result =
        PriorityQueue.dijkstraOpt[String, String, String, Int]("A"):
          case "A" => Left(Seq("B" -> 4, "C" -> 1))
          case "C" => Left(Seq("B" -> 2, "D" -> 5))
          case "B" => Left(Seq("D" -> 1))
          case "D" => Right("done")
          case _   => Left(Nil)

      assert(result == Some("done" -> 4))
    }
  }
