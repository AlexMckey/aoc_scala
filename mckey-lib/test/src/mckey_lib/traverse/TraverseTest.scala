package mckey_lib.traverse

import utest.*

object TraverseTest extends TestSuite:
  private val graph: Map[String, List[String]] = Map(
    "A" -> List("B", "C"),
    "B" -> List("D"),
    "C" -> List("D", "E"),
    "D" -> List("F"),
    "E" -> List("F"),
    "F" -> Nil
  )

  private val weightedGraph: Map[String, List[(String, Int)]] = Map(
    "Start" -> List("A" -> 5, "B" -> 2),
    "B"     -> List("A" -> 1, "Goal" -> 10),
    "A"     -> List("Goal" -> 2),
    "Goal"  -> Nil
  )

  private def neighbors(node: String): Iterable[String] =
    graph.getOrElse(node, Nil)

  private def weightedNeighbors(node: String): Iterable[(String, Int)] =
    weightedGraph.getOrElse(node, Nil)

  val tests = Tests {
    test("BFS finds shortest unweighted paths") {
      val bfs = BFS("A", neighbors)

      assert(bfs.search("F") == Some("F" -> 3))
      assert(bfs.findPath("F").contains(List("A", "B", "D", "F")))
      assert(bfs.findPathWithCost("F").contains(List("A" -> 0, "B" -> 1, "D" -> 2, "F" -> 3)))
      assert(bfs.findPath("missing").isEmpty)
    }

    test("BFS supports repeated independent runs") {
      val bfs = BFS("A", neighbors)

      assert(bfs.search("D").contains("D" -> 2))
      assert(bfs.search("F").contains("F" -> 3))
      assert(bfs.traverse == Map("A" -> 0, "B" -> 1, "C" -> 1, "D" -> 2, "E" -> 2, "F" -> 3))
    }

    test("BFS flood fill and components") {
      val componentNeighbors: String => Iterable[String] = {
        case "A" => List("B")
        case "B" => List("A")
        case "C" => List("D")
        case "D" => List("C")
        case _   => Nil
      }

      assert(BFS.floodFill("A", neighbors) == graph.keySet)
      assert(
        BFS.components(Set("A", "B", "C", "D"))(componentNeighbors).toSet ==
          Set(Set("A", "B"), Set("C", "D"))
      )
    }

    test("DFS reconstructs paths in start-to-target order") {
      val dfs = DFS("A", neighbors)
      val path = dfs.findPath("F").get

      assert(path.headOption.contains("A"))
      assert(path.lastOption.contains("F"))
      assert(path.sliding(2).forall {
        case List(from, to) => neighbors(from).toSet.contains(to)
        case _              => true
      })
    }

    test("DFS supports repeated independent runs") {
      val dfs = DFS("A", neighbors)

      assert(dfs.search("D").exists(_._1 == "D"))
      assert(dfs.search("F").exists(_._1 == "F"))
      assert(dfs.traverse.keySet == graph.keySet)
    }

    test("DFS finds all simple paths") {
      val paths = DFS.findAllPaths("A", neighbors)("F").toSet
      val expected = Set(
        List("A", "B", "D", "F"),
        List("A", "C", "D", "F"),
        List("A", "C", "E", "F")
      )

      assert(paths == expected)
    }

    test("Dijkstra finds the cheapest path") {
      val dijkstra = Dijkstra("Start", weightedNeighbors)

      assert(dijkstra.search("Goal") == Some("Goal" -> 5))
      assert(
        dijkstra.findPathWithCost("Goal").contains(
          List("Start" -> 0, "B" -> 2, "A" -> 3, "Goal" -> 5)
        )
      )
    }

    test("Dijkstra.long(...).distanceTo bridges to PriorityQueue for Long costs") {
      val neighbors: String => Iterable[(String, Long)] = {
        case "Start" => List("A" -> 5L, "B" -> 2L)
        case "B"     => List("A" -> 1L, "Goal" -> 10L)
        case "A"     => List("Goal" -> 2L)
        case _       => Nil
      }

      val dijkstra = Dijkstra.long("Start", neighbors)
      assert(dijkstra.distanceTo("Goal").contains(5L))
      assert(dijkstra.distanceTo("Missing").isEmpty)
      assert(dijkstra.search("Goal").contains("Goal" -> 5L))
    }

    test("Dijkstra supports repeated independent runs") {
      val dijkstra = Dijkstra("Start", weightedNeighbors)

      assert(dijkstra.search("A").contains("A" -> 3))
      assert(dijkstra.search("Goal").contains("Goal" -> 5))
    }

    test("Dijkstra rejects negative edges") {
      val invalid: String => Iterable[(String, Int)] = {
        case "Start" => List("Goal" -> -1)
        case _       => Nil
      }

      assertThrows[IllegalArgumentException]:
        Dijkstra("Start", invalid).search("Goal")
    }

    test("Dijkstra skips unrepresentable cost branches") {
      val overflowing: String => Iterable[(String, Int)] = {
        case "Start" => List("Overflow" -> 10, "Goal" -> 20)
        case "Overflow" => List("Beyond" -> Int.MaxValue)
        case _       => Nil
      }

      val dijkstra = Dijkstra("Start", overflowing)
      assert(dijkstra.search("Goal") == Some("Goal" -> 20))
      assert(!dijkstra.traverse.contains("Beyond"))
    }

    test("AStar finds the cheapest path") {
      val aStar = AStar("Start", weightedNeighbors)(_ => 0)

      assert(aStar.search("Goal") == Some("Goal" -> 5))
      assert(
        aStar.findPathWithCost("Goal").contains(
          List("Start" -> 0, "B" -> 2, "A" -> 3, "Goal" -> 5)
        )
      )
    }

    test("AStar heuristic affects expansion order") {
      val expanded = collection.mutable.ListBuffer.empty[String]
      val heuristicGraph: Map[String, List[(String, Int)]] = Map(
        "Start" -> List("Noise" -> 1, "Good" -> 1),
        "Noise" -> List("Noise2" -> 1),
        "Noise2" -> Nil,
        "Good" -> List("Goal" -> 1),
        "Goal" -> Nil
      )
      val heuristic: String => Int =
        case "Noise" | "Noise2" => 100
        case _                  => 0
      def tracked(node: String): Iterable[(String, Int)] =
        expanded += node
        heuristicGraph.getOrElse(node, Nil)

      assert(AStar("Start", tracked)(heuristic).search("Goal").contains("Goal" -> 2))
      assert(!expanded.contains("Noise"))
    }

    test("AStar supports repeated independent runs") {
      val aStar = AStar("Start", weightedNeighbors)(_ => 0)

      assert(aStar.search("A").contains("A" -> 3))
      assert(aStar.search("Goal").contains("Goal" -> 5))
    }

    test("AStar accepts a predicate goal") {
      val aStar = AStar("Start", weightedNeighbors)(_ => 0)

      assert(aStar.search(_.startsWith("G")).contains("Goal" -> 5))
    }

    test("AStar.uniform prices every edge at 1") {
      assert(AStar.uniform("A", neighbors)(_ => 0).search("F").contains("F" -> 3))
    }

    test("AStar skips unrepresentable costs and keeps a Long priority") {
      val overflowing: String => Iterable[(String, Int)] = {
        case "Start" => List("Overflow" -> 10, "DeadEnd" -> 1, "Goal" -> 20)
        case "Overflow" => List("Beyond" -> Int.MaxValue)
        case _          => Nil
      }
      val heuristic: String => Int =
        case "DeadEnd" => Int.MaxValue
        case _         => 0

      val aStar = AStar("Start", overflowing)(heuristic)
      assert(aStar.search("Goal") == Some("Goal" -> 20))
      assert(!aStar.traverse.contains("Beyond"))
    }

    test("AStar validates the heuristic at its target") {
      val graph: String => Iterable[(String, Int)] = {
        case "Start" => List("Goal" -> 1)
        case _       => Nil
      }

      assertThrows[IllegalArgumentException]:
        AStar("Start", graph)(_ => 1).search("Goal")
    }

    test("AStar rejects a predicate goal whose heuristic is not zero") {
      val graph: String => Iterable[(String, Int)] = {
        case "Start" => List("Goal" -> 1)
        case _       => Nil
      }

      assertThrows[IllegalArgumentException]:
        AStar("Start", graph)(_ => 1).search(_ == "Goal")
    }

    test("AStar reopens a node for an admissible but inconsistent heuristic") {
      val graph = Map(
        "Start" -> List("A" -> 2, "B" -> 1),
        "B" -> List("A" -> 0),
        "A" -> List("Goal" -> 2),
        "Goal" -> Nil
      )
      val heuristic = Map("Start" -> 3, "A" -> 0, "B" -> 2, "Goal" -> 0)

      assert(AStar("Start", graph.getOrElse(_, Nil))(heuristic).search("Goal") == Some("Goal" -> 3))
    }

    test("TSort puts dependencies before dependents") {
      val result = TSort(
        List("A", "B", "C"),
        Map("A" -> List("B"), "B" -> List("C"), "C" -> Nil)
      )

      assert(result == Right(List("C", "B", "A")))
    }

    test("TSort detects cycles") {
      val result = TSort(
        List("A", "B", "C"),
        Map("A" -> List("B"), "B" -> List("C"), "C" -> List("A"))
      )

      assert(result.left.exists(_.contains("Cycle")))
    }

    test("TSort handles deep dependency chains without recursion") {
      val size = 20000
      val dependencyGraph =
        (1 until size).iterator.map(node => node -> List(node + 1)).toMap
      val result = TSort(List(1), dependencyGraph)

      assert(result.exists(order => order.head == size && order.last == 1))
    }

    test("TSort.fromEdges includes all edge endpoints") {
      val result = TSort.fromEdges(List("A" -> "B", "B" -> "C", "A" -> "D"))

      assert(result.exists(_.toSet == Set("A", "B", "C", "D")))
    }
  }

end TraverseTest
