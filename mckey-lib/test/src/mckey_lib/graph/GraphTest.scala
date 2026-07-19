package mckey_lib.graph

import mckey_lib.traverse.BFS
import utest.*

object GraphTest extends TestSuite:
  val tests = Tests {
    // ======================================================================
    // Edge
    // ======================================================================
    test("Edge — создание и toString") {
      val e = Edge(1, 2)
      assert(e.from == 1)
      assert(e.to == 2)
      assert(e.toString == "1->2")
    }

    test("Edge.reverse — меняет местами from и to") {
      val e = Edge(1, 2)
      val r = e.reverse
      assert(r == Edge(2, 1))
    }

    // ======================================================================
    // Graph.empty
    // ======================================================================
    test("Graph.empty — пустой граф") {
      val g = Graph.empty[Int]
      assert(g.vertices.isEmpty)
      assert(g.edges.isEmpty)
      assert(g.isEmpty)
      assert(!g.nonEmpty)
      assert(g.vertexCount == 0)
      assert(g.edgeCount == 0)
    }

    // ======================================================================
    // Graph.fromEdges
    // ======================================================================
    test("Graph.fromEdges — простой граф") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3), Edge(3, 1)))
      assert(g.vertices == Set(1, 2, 3))
      assert(g.edgeCount == 3)
      assert(!g.isEmpty)
      assert(g.nonEmpty)
    }

    test("Graph.fromEdges — изолированная вершина") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(1, 3)))
      assert(g.vertices == Set(1, 2, 3))
      // вершина 3 есть, но у неё нет исходящих рёбер
      assert(g.neighbors(3).isEmpty)
    }

    // ======================================================================
    // hasVertex / hasEdge
    // ======================================================================
    test("hasVertex / hasEdge") {
      val g = Graph.fromEdges(List(Edge("a", "b"), Edge("b", "c")))
      assert(g.hasVertex("a"))
      assert(g.hasVertex("c"))
      assert(!g.hasVertex("z"))
      assert(g.hasEdge("a", "b"))
      assert(!g.hasEdge("b", "a"))
      assert(!g.hasEdge("a", "z"))
    }

    // ======================================================================
    // neighbors / degree
    // ======================================================================
    test("neighbors / incomingNeighbors / degree") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(1, 3), Edge(2, 3)))
      assert(g.neighbors(1) == Set(2, 3))
      assert(g.neighbors(2) == Set(3))
      assert(g.neighbors(3) == Set())
      assert(g.incomingNeighbors(3) == Set(1, 2))
      assert(g.degree(1) == 2)
      assert(g.degree(2) == 1)
      assert(g.degree(3) == 0)
      assert(g.inDegree(3) == 2)
    }

    test("neighbors — несуществующая вершина") {
      val g = Graph.fromEdges(List(Edge(1, 2)))
      assert(g.neighbors(99).isEmpty)
      assert(g.degree(99) == 0)
    }

    // ======================================================================
    // bidirectional
    // ======================================================================
    test("bidirectional — добавляет обратные рёбра") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3))).bidirectional
      assert(g.hasEdge(1, 2))
      assert(g.hasEdge(2, 1))
      assert(g.hasEdge(2, 3))
      assert(g.hasEdge(3, 2))
      assert(g.edgeCount == 4)
    }

    // ======================================================================
    // paths
    // ======================================================================
    test("paths — прямой путь") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3), Edge(1, 3)))
      def toVertices(edges: List[Edge[Int]]): List[Int] =
        edges.head.from +: edges.map(_.to)
      val allPaths = g.paths(1, 3).toList
      assert(allPaths.exists(p => toVertices(p) == List(1, 2, 3)))
      assert(allPaths.exists(p => toVertices(p) == List(1, 3)))
      assert(allPaths.size == 2)
    }

    test("paths — start == goal — пустой путь") {
      val g = Graph.fromEdges(List(Edge(1, 2)))
      val allPaths = g.paths(1, 1).toList
      assert(allPaths.size == 1)
      assert(allPaths.head.isEmpty)
    }

    test("paths — нет пути") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(3, 4)))
      assert(g.paths(1, 4).isEmpty)
    }

    test("paths — избегает циклов") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3), Edge(3, 1)))
      val allPaths = g.paths(1, 3).toList
      // должен найти ровно один путь: 1→2→3 (1→3 нет, а 1→2→3→1→2→3 зациклится)
      assert(allPaths.size == 1)
      assert(allPaths.head.map(_.to) == List(2, 3))
    }

    test("paths — разветвлённый граф") {
      val g = Graph.fromEdges(List(
        Edge(1, 2), Edge(1, 3),
        Edge(2, 4), Edge(3, 4),
        Edge(4, 5)
      ))
      val allPaths = g.paths(1, 5).toList
      assert(allPaths.size == 2) // 1→2→4→5 и 1→3→4→5
    }

    // ======================================================================
    // shortestPaths
    // ======================================================================
    test("shortestPaths — кратчайшие пути") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(1, 3), Edge(2, 4), Edge(3, 4)))
      val paths = g.shortestPaths(1, 4).toList
      assert(paths.forall(p => p.size == 2)) // оба пути длины 2
      assert(paths.size == 2)
    }

    test("shortestPaths — start == goal") {
      val g = Graph.fromEdges(List(Edge(1, 2)))
      assert(g.shortestPaths(1, 1).toList == List(List.empty))
    }

    test("shortestPaths — нет пути") {
      val g = Graph.fromEdges(List(Edge(1, 2)))
      assert(g.shortestPaths(1, 5).isEmpty)
    }

    test("shortestPaths stops after the shortest BFS layer") {
      val goal = 1000
      val layers = (1 to 18).map(i => List(i * 2, i * 2 + 1))
      val edges =
        List(Edge(0, goal)) ++
          layers.head.map(Edge(0, _)) ++
          layers.sliding(2).flatMap:
            case Seq(previous, next) => for from <- previous; to <- next yield Edge(from, to)
          ++ layers.last.map(Edge(_, goal))
      val g = Graph.fromEdges(edges)

      assert(g.shortestPaths(0, goal).toList == List(List(Edge(0, goal))))
    }

    // ======================================================================
    // toposort
    // ======================================================================
    test("toposort — DAG") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(1, 3), Edge(2, 4), Edge(3, 4)))
      val result = g.toposort
      assert(result.isRight)
      val order = result.toOption.get
      // 1 должен быть перед 2 и 3; 2 и 3 перед 4
      assert(order.indexOf(1) < order.indexOf(2))
      assert(order.indexOf(1) < order.indexOf(3))
      assert(order.indexOf(2) < order.indexOf(4))
      assert(order.indexOf(3) < order.indexOf(4))
    }

    test("toposort — одна вершина") {
      val g = Graph.fromEdges(List(Edge(1, 1))) // петля
      // петля считается циклом? вершина 1 зависит от себя
      // с onGuard: 1→1, visiting=(1), натыкаемся на visiting → Left
      val result = g.toposort
      assert(result.isLeft)
    }

    test("toposort — пустой граф") {
      val g = Graph.empty[Int]
      val result = g.toposort
      assert(result == Right(List.empty))
    }

    test("toposort — граф с циклом") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3), Edge(3, 1)))
      val result = g.toposort
      assert(result.isLeft)
      assert(result.left.exists(_.contains("Cycle")))
    }

    test("toposort — изолированные вершины") {
      val g = Graph.fromEdges(List(Edge(2, 3)))
      // вершины: 1 нет, 2, 3. toposort должен дать [2, 3] или [3, 2]
      // Результат: 2 перед 3
      val result = g.toposort
      assert(result.isRight)
      val order = result.toOption.get
      assert(order.contains(2))
      assert(order.contains(3))
      assert(order.indexOf(2) < order.indexOf(3))
    }

    // ======================================================================
    // equals
    // ======================================================================
    test("equals — одинаковые графы равны") {
      val g1 = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3)))
      val g2 = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3)))
      assert(g1 == g2)
    }

    test("equals — одинаковая структура, разный порядок") {
      val g1 = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3)))
      val g2 = Graph.fromEdges(List(Edge(2, 3), Edge(1, 2)))
      assert(g1 == g2)
    }

    test("equals — разные графы не равны") {
      val g1 = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3)))
      val g2 = Graph.fromEdges(List(Edge(1, 3)))
      assert(g1 != g2)
    }

    test("equals/hashCode — equal graphs share hash and work in HashSet") {
      val g1 = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3)))
      val g2 = Graph.fromEdges(List(Edge(2, 3), Edge(1, 2)))
      assert(g1.hashCode() == g2.hashCode())
      assert(Set(g1).contains(g2))
    }

    test("asNeighbors / bfs bridge to traverse") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3)))
      assert(g.bfs(1).distanceTo(3).contains(2))
      assert(BFS(1, g.asNeighbors).distanceTo(3).contains(2))
    }

    test("stronglyConnectedComponents via Kosaraju") {
      val g = Graph.fromEdges(List(
        Edge(1, 2), Edge(2, 3), Edge(3, 1),
        Edge(3, 4), Edge(4, 5), Edge(5, 4)
      ))
      val components = g.stronglyConnectedComponents.map(_.toSet).toSet
      assert(components == Set(Set(1, 2, 3), Set(4, 5)))
    }

    test("stronglyConnectedComponents keeps isolated and self-loop vertices") {
      val g = Graph.fromEdges(List(Edge(1, 1), Edge(2, 3)))
      val components = g.stronglyConnectedComponents.toSet

      assert(components == Set(Set(1), Set(2), Set(3)))
    }

    // ======================================================================
    // LabeledEdge
    // ======================================================================
    test("LabeledEdge — создание и toString") {
      val e = LabeledEdge(1, 2, "x")
      assert(e.from == 1)
      assert(e.to == 2)
      assert(e.label == "x")
      assert(e.toString == "1-[x]->2")
    }

    test("LabeledEdge.reverse — меняет местами from/to, сохраняет label") {
      val e = LabeledEdge(1, 2, "test")
      val r = e.reverse
      assert(r == LabeledEdge(2, 1, "test"))
    }

    // ======================================================================
    // LabeledGraph.empty
    // ======================================================================
    test("LabeledGraph.empty — пустой граф") {
      val g = LabeledGraph.empty[Int, String]
      assert(g.vertices.isEmpty)
      assert(g.edges.isEmpty)
    }

    // ======================================================================
    // LabeledGraph.fromEdges
    // ======================================================================
    test("LabeledGraph.fromEdges — простой граф") {
      val g = LabeledGraph.fromEdges(List(
        LabeledEdge(1, 2, "a"),
        LabeledEdge(2, 3, "b"),
      ))
      assert(g.vertices == Set(1, 2, 3))
      assert(g.edges.size == 2)
    }

    // ======================================================================
    // LabeledGraph.bidirectional
    // ======================================================================
    test("LabeledGraph.bidirectional — добавляет обратные рёбра с тем же label") {
      val g = LabeledGraph.fromEdges(List(
        LabeledEdge(1, 2, "x"),
      )).bidirectional
      assert(g.edges.size == 2)
      assert(g.edges.contains(LabeledEdge(1, 2, "x")))
      assert(g.edges.contains(LabeledEdge(2, 1, "x")))
    }

    // ======================================================================
    // LabeledGraph.paths / shortestPaths
    // ======================================================================
    test("LabeledGraph.paths — находит пути с учётом label") {
      val g = LabeledGraph.fromEdges(List(
        LabeledEdge(1, 2, "a"),
        LabeledEdge(2, 3, "b"),
        LabeledEdge(1, 3, "c"),
      ))
      val allPaths = g.paths(1, 3).toList
      // 1→2→3 и 1→3 — два пути
      assert(allPaths.size == 2)
      assert(allPaths.exists(p => p.map(_.label) == List("a", "b")))
      assert(allPaths.exists(p => p.map(_.label) == List("c")))
    }

    test("LabeledGraph.shortestPaths — среди путей с label") {
      val g = LabeledGraph.fromEdges(List(
        LabeledEdge(1, 2, "a"),
        LabeledEdge(2, 3, "b"),
        LabeledEdge(1, 3, "c"),
      ))
      val paths = g.shortestPaths(1, 3).toList
      assert(paths.size == 1) // только прямой путь 1→3 (длина 1)
      assert(paths.head.map(_.label) == List("c"))
    }

    // ======================================================================
    // LabeledGraph.toposort
    // ======================================================================
    test("LabeledGraph.toposort — DAG") {
      val g = LabeledGraph.fromEdges(List(
        LabeledEdge(1, 2, "a"),
        LabeledEdge(2, 3, "b"),
      ))
      val result = g.toposort
      assert(result == Right(List(1, 2, 3)))
    }

    test("LabeledGraph.toposort — цикл") {
      val g = LabeledGraph.fromEdges(List(
        LabeledEdge(1, 2, "a"),
        LabeledEdge(2, 1, "b"),
      ))
      val result = g.toposort
      assert(result.isLeft)
    }

    // ======================================================================
    // LabeledGraph.mapEdgeLabels
    // ======================================================================
    test("mapEdgeLabels — преобразует label всех рёбер") {
      val g = LabeledGraph.fromEdges(List(
        LabeledEdge(1, 2, 10),
        LabeledEdge(2, 3, 20),
      ))
      val mapped = g.mapEdgeLabels(_ * 2)
      assert(mapped.edges == Set(
        LabeledEdge(1, 2, 20),
        LabeledEdge(2, 3, 40),
      ))
    }

    test("mapEdgeLabels — пустой граф") {
      val g = LabeledGraph.empty[Int, Int]
      val mapped = g.mapEdgeLabels(_ => 0)
      assert(mapped.edges.isEmpty)
      assert(mapped.vertices.isEmpty)
    }

    // ======================================================================
    // LabeledGraph.equals
    // ======================================================================
    test("LabeledGraph — одинаковые графы равны") {
      val g1 = LabeledGraph.fromEdges(List(LabeledEdge(1, 2, "a")))
      val g2 = LabeledGraph.fromEdges(List(LabeledEdge(1, 2, "a")))
      assert(g1 == g2)
    }

    test("LabeledGraph — разные label ≠ равны") {
      val g1 = LabeledGraph.fromEdges(List(LabeledEdge(1, 2, "a")))
      val g2 = LabeledGraph.fromEdges(List(LabeledEdge(1, 2, "b")))
      assert(g1 != g2)
    }

    // ======================================================================
    // Сложные сценарии
    // ======================================================================
    test("путь через bidirectional — неориентированный граф") {
      val g = Graph.fromEdges(List(Edge(1, 2), Edge(2, 3))).bidirectional
      val paths = g.shortestPaths(1, 3).toList
      assert(paths.size == 1)
      assert(paths.head.map(_.to) == List(2, 3))
    }

    test("множество кратчайших путей в LabeledGraph") {
      val g = LabeledGraph.fromEdges(List(
        LabeledEdge(1, 2, "a"),
        LabeledEdge(1, 3, "b"),
        LabeledEdge(2, 4, "c"),
        LabeledEdge(3, 4, "d"),
        LabeledEdge(4, 5, "e"),
      ))
      val paths = g.shortestPaths(1, 5).toList
      assert(paths.size == 2) // 1→2→4→5 и 1→3→4→5
      assert(paths.forall(_.size == 3))
    }
  }
