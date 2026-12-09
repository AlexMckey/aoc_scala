package year2026.day09array

import mckey_lib.aoc.*
import mckey_lib.syntax.*
import mckey_lib.geometry.grid.{Dir, Pos}
import mckey_lib.grid.CharGrid
import year2026.Year2026Day
import Dir.asGridDir

import scala.collection.mutable

/** Degree-2 completion on numbered grid edges.
  *
  * Each open cell keeps exactly two links. Known pipe tiles fix theirs immediately.
  * A cell with no remaining choice takes every undecided link, and a cell that
  * already has two drops the rest. Part 2 also rejects a link inside a component
  * while another component is still open, so the links form one cycle.
  */
object Day09 extends Year2026Day[Rest](9, "Peaceful Parlor", "array"):

  private val Unknown: Byte = 0
  private val On: Byte = 1
  private val Off: Byte = 2

  private val shapes: Map[Char, Set[Dir]] = Map(
    '|' -> "UD",
    '-' -> "LR",
    'F' -> "DR",
    '7' -> "DL",
    'L' -> "UR",
    'J' -> "UL",
  ).map((ch, cs) => ch -> cs.map(_.asGridDir).toSet)

  private val shapeOf: Map[Set[Dir], Char] = shapes.swap.get
  private val baseTime: Map[Char, Int] = Map('|' -> 2, '-' -> 3, 'F' -> 5, '7' -> 7, 'L' -> 11, 'J' -> 13)

  private final class Layout(input: String):
    private val grid = CharGrid.fromString(input)
    private val pos: Array[Pos] = grid.iterator.collect { case (p, tile) if tile != '#' => p }.toArray
    private val index: Map[Pos, Int] = pos.iterator.zipWithIndex.toMap
    private val (edgeU, edgeV, adj) =
      val u, v = mutable.ArrayBuffer.empty[Int]
      val incident = Array.fill(pos.length)(mutable.ArrayBuffer.empty[Int])
      for
        i <- pos.indices
        q <- pos(i).nearAxis
        j <- index.get(q)
        if i < j
      do
        val edge = u.length
        u += i
        v += j
        incident(i) += edge
        incident(j) += edge
      (u.toArray, v.toArray, incident.map(_.toArray))

    private val state = new Array[Byte](edgeU.length)
    private val degree = new Array[Int](pos.length)
    private val openCount = Array.tabulate(pos.length)(adj(_).length)

    private def other(edge: Int, cell: Int): Int =
      val u = edgeU(edge)
      if u == cell then edgeV(edge) else u

    private def decide(edge: Int, next: Byte): Unit =
      if state(edge) == Unknown then
        state(edge) = next
        val u = edgeU(edge)
        val v = edgeV(edge)
        openCount(u) -= 1
        openCount(v) -= 1
        if next == On then
          degree(u) += 1
          degree(v) += 1

    private def propagate(): Unit =
      val queue = mutable.Queue.from(pos.indices)
      while queue.nonEmpty do
        val cell = queue.dequeue()
        val open = openCount(cell)
        if open != 0 then
          val linked = degree(cell)
          val next = if linked == 2 then Off else if linked + open <= 2 then On else Unknown
          if next != Unknown then
            for edge <- adj(cell) if state(edge) == Unknown do
              decide(edge, next)
              queue.enqueue(edgeU(edge))
              queue.enqueue(edgeV(edge))

    /** Same-component links would close a loop before every cell is in it. */
    private def forbidEarlyLoops(): Boolean =
      val parent = Array.tabulate(pos.length)(identity)
      def find(cell: Int): Int =
        var current = cell
        while parent(current) != current do
          parent(current) = parent(parent(current))
          current = parent(current)
        current
      var components = pos.length
      for edge <- state.indices if state(edge) == On do
        val left = find(edgeU(edge))
        val right = find(edgeV(edge))
        if left != right then
          parent(right) = left
          components -= 1
      if components <= 1 then false
      else
        var changed = false
        for edge <- state.indices if state(edge) == Unknown && find(edgeU(edge)) == find(edgeV(edge)) do
          decide(edge, Off)
          changed = true
        changed

    private def forceKnown(): Unit =
      for i <- pos.indices do
        shapes.get(grid(pos(i))).foreach: dirs =>
          val wanted = dirs.flatMap(d => index.get(pos(i) + d))
          for edge <- adj(i) do
            decide(edge, if wanted.contains(other(edge, i)) then On else Off)

    def printTime(singleLoop: Boolean): Long =
      forceKnown()
      propagate()
      if singleLoop then
        while forbidEarlyLoops() do propagate()
      var sum = 0L
      for i <- pos.indices if degree(i) == 2 do
        val at = pos(i)
        val dirs = adj(i).iterator.filter(edge => state(edge) == On).map(edge => Dir.between(at, pos(other(edge, i)))).toSet
        sum += baseTime(shapeOf(dirs)).toLong * (1 + at.y + 1000 * at.x)
      sum

  override def part1(input: String): EResult =
    Layout(input).printTime(singleLoop = false).toRight

  override def part2(input: String): EResult =
    Layout(input).printTime(singleLoop = true).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "...#..\n......\nF...F.\nL..7..\n......\n...#..",
      Some(290521) -> Some(662985),
    ),
    TestCase(
      "Test2", "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n..........",
      Some(1853455) -> Some(2663193),
    ),
  )

  override val expected: ExpectedResult = Some(7968858132L) -> Some(8735546897L)

@main def run(): Unit = Day09.runStandalone

//Year 2026 Day 09 array: Peaceful Parlor
//   === TEST: Test1 ===
// [V] Part 1: 290521
// [V] Part 2: 662985
//   === TEST: Test2 ===
// [V] Part 1: 1853455
// [V] Part 2: 2663193
//
//=== Running on Real Data ===
//Year 2026 Day 09 array: Peaceful Parlor
//     Parse : [ 0.05ms |  775,90KB ]
// [V] Part 1: [ 152.ms |   25,34MB ] -> 7968858132
// [V] Part 2: [ 109.ms |   37,69MB ] -> 8735546897
