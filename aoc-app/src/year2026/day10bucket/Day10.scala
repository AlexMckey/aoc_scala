package year2026.day10bucket

import mckey_lib.Neighbors
import mckey_lib.aoc.*
import mckey_lib.syntax.*
import mckey_lib.geometry.grid.{Dirs, Pos}
import mckey_lib.grid.CharGrid
import mckey_lib.traverse.BFS
import year2026.Year2026Day

import scala.collection.mutable

/** Joint moves over corridor positions packed into one Long.
  *
  * Walls give every robot its own corridor. A state stores those local
  * positions, and the queue is ordered by steps taken plus the farthest
  * robot's remaining distance.
  */
object Day10 extends Year2026Day[List[CharGrid]](10, "Icy Expanse", "bucket"):

  private val dx = Array(0, 1, 0, -1)
  private val dy = Array(-1, 0, 1, 0)

  private final class Corridor(val move: Array[Array[Int]], val dist: Array[Int], val start: Int, val goal: Int)

  private final class Bucket:
    private var states = new Array[Long](16)
    private var costs = new Array[Int](16)
    private var head = 0
    private var size = 0
    var polledState: Long = 0L
    var polledCost: Int = 0

    def isEmpty: Boolean = size == 0

    def clear(): Unit =
      head = 0
      size = 0

    def add(state: Long, gCost: Int): Unit =
      if size == states.length then
        val grownStates = new Array[Long](states.length * 2)
        val grownCosts = new Array[Int](states.length * 2)
        var i = 0
        while i < size do
          val index = (head + i) & (states.length - 1)
          grownStates(i) = states(index)
          grownCosts(i) = costs(index)
          i += 1
        states = grownStates
        costs = grownCosts
        head = 0
      val index = (head + size) & (states.length - 1)
      states(index) = state
      costs(index) = gCost
      size += 1

    def poll(): Unit =
      polledState = states(head)
      polledCost = costs(head)
      head = (head + 1) & (states.length - 1)
      size -= 1

  /** Open-addressed `Long -> g`. Missing keys read as `Int.MaxValue`. */
  private final class CostMap(capacity: Int):
    require((capacity & (capacity - 1)) == 0, s"capacity must be a power of two, got $capacity")
    private var keys = new Array[Long](capacity)
    private var costs = new Array[Int](capacity)
    private var mask = keys.length - 1
    private var used = 0

    private def mix(state: Long): Int =
      var z = state
      z = (z ^ (z >>> 30)) * 0xbf58476d1ce4e5b9L
      z = (z ^ (z >>> 27)) * 0x94d049bb133111ebL
      z = z ^ (z >>> 31)
      z.toInt

    def apply(state: Long): Int =
      var slot = mix(state) & mask
      while costs(slot) != 0 do
        if keys(slot) == state then return costs(slot) - 1
        slot = (slot + 1) & mask
      Int.MaxValue

    def improve(state: Long, gCost: Int): Boolean =
      if used * 2 >= keys.length then grow()
      var slot = mix(state) & mask
      while costs(slot) != 0 && keys(slot) != state do
        slot = (slot + 1) & mask
      val stored = costs(slot)
      if stored == 0 then
        keys(slot) = state
        costs(slot) = gCost + 1
        used += 1
        true
      else if gCost < stored - 1 then
        costs(slot) = gCost + 1
        true
      else false

    private def grow(): Unit =
      val oldKeys = keys
      val oldCosts = costs
      keys = new Array[Long](oldKeys.length * 2)
      costs = new Array[Int](keys.length)
      mask = keys.length - 1
      used = 0
      var i = 0
      while i < oldKeys.length do
        if oldCosts(i) != 0 then insert(oldKeys(i), oldCosts(i) - 1)
        i += 1

    private def insert(state: Long, gCost: Int): Unit =
      var slot = mix(state) & mask
      while costs(slot) != 0 do
        slot = (slot + 1) & mask
      keys(slot) = state
      costs(slot) = gCost + 1
      used += 1

    def clear(): Unit =
      java.util.Arrays.fill(costs, 0)
      used = 0

  private val costMap = new CostMap(1 << 18)
  private var bucketSlots = new Array[Bucket](256)

  private def eachNear(g: CharGrid): Neighbors[Pos] =
    g.near(Dirs.Axis)((g, _, n) => g(n) != '#')

  private def eachDist(g: CharGrid): Int =
    val robots = g.allPosOf('@')
    robots.map(p => BFS(p, eachNear(g)).search(g(_) == 'S').get._2).sum

  private def bitsFor(size: Int): Int =
    var bits = 1
    var cap = 2
    while cap < size do
      bits += 1
      cap <<= 1
    bits

  private def corridorFrom(cells: Array[Char], seen: Array[Boolean], width: Int, height: Int, origin: Int): Corridor =
    val members = mutable.ArrayBuffer.empty[Int]
    val queue = mutable.Queue(origin)
    seen(origin) = true
    while queue.nonEmpty do
      val current = queue.dequeue()
      members += current
      val x = current % width
      val y = current / width
      var dir = 0
      while dir < 4 do
        val nx = x + dx(dir)
        val ny = y + dy(dir)
        if nx >= 0 && ny >= 0 && nx < width && ny < height then
          val next = ny * width + nx
          if cells(next) != '#' && !seen(next) then
            seen(next) = true
            queue.enqueue(next)
        dir += 1

    val size = members.length
    var shelter = -1
    var robots = 0
    var shelters = 0
    var i = 0
    while i < size do
      cells(members(i)) match
        case '@' => robots += 1
        case 'S' =>
          shelters += 1
          shelter = i
        case _ =>
      i += 1
    require(robots == 1 && shelters == 1, s"expected one robot and one shelter, got $robots and $shelters")

    val move = Array.ofDim[Int](4, size)
    val local = mutable.HashMap.empty[Int, Int]
    i = 0
    while i < size do
      local(members(i)) = i
      i += 1
    i = 0
    while i < size do
      val id = members(i)
      val x = id % width
      val y = id / width
      var dir = 0
      while dir < 4 do
        val nx = x + dx(dir)
        val ny = y + dy(dir)
        val next = ny * width + nx
        move(dir)(i) =
          if nx >= 0 && ny >= 0 && nx < width && ny < height && local.contains(next) then local(next)
          else i
        dir += 1
      i += 1

    val dist = Array.fill(size)(-1)
    val bfs = mutable.Queue(shelter)
    dist(shelter) = 0
    while bfs.nonEmpty do
      val current = bfs.dequeue()
      val soFar = dist(current)
      var dir = 0
      while dir < 4 do
        val next = move(dir)(current)
        if next != current && dist(next) < 0 then
          dist(next) = soFar + 1
          bfs.enqueue(next)
        dir += 1
    Corridor(move, dist, 0, shelter)

  private def synchroDist(g: CharGrid): Int =
    val width = g.width
    val height = g.height
    val area = width * height
    val cells = new Array[Char](area)
    var i = 0
    while i < area do
      cells(i) = g(Pos(i % width, i / width))
      i += 1
    val seen = new Array[Boolean](area)
    val corridors = mutable.ArrayBuffer.empty[Corridor]
    i = 0
    while i < area do
      if cells(i) == '@' && !seen(i) then corridors += corridorFrom(cells, seen, width, height, i)
      i += 1

    val count = corridors.length
    val shift = new Array[Int](count)
    val mask = new Array[Long](count)
    var bit = 0
    i = 0
    while i < count do
      val bits = bitsFor(corridors(i).dist.length)
      shift(i) = bit
      mask(i) = (1L << bits) - 1
      bit += bits
      i += 1
    require(bit <= 64, s"packed robot state needs $bit bits")

    def pack(at: Corridor => Int): Long =
      var packed = 0L
      var r = 0
      while r < count do
        packed |= at(corridors(r)).toLong << shift(r)
        r += 1
      packed

    synchroSearch(corridors.toArray, shift, mask, pack(_.start), pack(_.goal))

  private def synchroSearch(
      corridors: Array[Corridor],
      shift: Array[Int],
      mask: Array[Long],
      start: Long,
      goal: Long
  ): Int =
    val count = corridors.length

    def remaining(state: Long): Int =
      var best = 0
      var r = 0
      while r < count do
        val index = ((state >>> shift(r)) & mask(r)).toInt
        val distance = corridors(r).dist(index)
        if distance > best then best = distance
        r += 1
      best

    def step(state: Long, dir: Int): Long =
      var packed = 0L
      var r = 0
      while r < count do
        val index = ((state >>> shift(r)) & mask(r)).toInt
        packed |= corridors(r).move(dir)(index).toLong << shift(r)
        r += 1
      packed

    costMap.clear()
    var slot = 0
    while slot < bucketSlots.length do
      if bucketSlots(slot) != null then bucketSlots(slot).clear()
      slot += 1
    val startEstimate = remaining(start)
    if startEstimate >= bucketSlots.length then
      bucketSlots = java.util.Arrays.copyOf(bucketSlots, startEstimate + 1)
    var buckets = bucketSlots
    costMap.improve(start, 0)
    if buckets(startEstimate) == null then buckets(startEstimate) = new Bucket
    buckets(startEstimate).add(start, 0)
    var cursor = startEstimate

    while cursor < buckets.length do
      val bucket = buckets(cursor)
      if bucket == null || bucket.isEmpty then cursor += 1
      else
        bucket.poll()
        val state = bucket.polledState
        val gCost = bucket.polledCost
        if costMap(state) == gCost then
          if state == goal then return gCost
          var dir = 0
          while dir < 4 do
            val next = step(state, dir)
            if next != state then
              val nextCost = gCost + 1
              if costMap.improve(next, nextCost) then
                val estimate = nextCost + remaining(next)
                if estimate >= buckets.length then
                  buckets = java.util.Arrays.copyOf(buckets, math.max(estimate + 1, buckets.length * 2))
                  bucketSlots = buckets
                if buckets(estimate) == null then buckets(estimate) = new Bucket
                buckets(estimate).add(next, nextCost)
            dir += 1

    throw new NoSuchElementException("no synchronized path")

  private def calcDists(gs: List[CharGrid])(f: CharGrid => Int): Long =
    gs.map(f).map(_.toLong).product

  override def part1(regions: List[CharGrid]): EResult =
    calcDists(regions)(eachDist).toRight

  override def part2(regions: List[CharGrid]): EResult =
    calcDists(regions)(synchroDist).toRight

  override val tests: List[TestCase] = List(
    TestCase(
      "Test1", "###################\n#@#...#@....#@....#\n#.#.#.#.###.#.#####\n#...#.#.#.#.#.#...#\n#.#####.#.#.#.#.#.#\n#....S#...#S#...#S#\n###################\n\n#########################\n#@..#.#@....#@..#.#@....#\n#.###.#.#####.#.#.#####.#\n#.....#.#...#.#.#.#.#...#\n#####.#.#.###.###.#.#.###\n#....S#....S#....S#....S#\n#########################\n\n#########################\n#@..#...#@....#.#@......#\n#.#.#.#.#.#####.#.#.#####\n#.#...#.#.#.....#.#.....#\n#.#######.#.###.#.#####.#\n#...#...#.#...#.#.#...#.#\n#.#.#.###.###.#.#.###.#.#\n#.#....S#.....#S#...#..S#\n#########################",
      Some(48384L) -> Some(11424),
    ),
  )

  override val expected: ExpectedResult = Some(48467607552L) -> Some(1118870972L)

@main def run(): Unit = Day10.runStandalone

//Year 2026 Day 10 bucket: Icy Expanse
//   === TEST: Test1 ===
// [V] Part 1: 48384
// [V] Part 2: 11424
//
//=== Running on Real Data ===
//Year 2026 Day 10 bucket: Icy Expanse
//     Parse : [ 3.59ms |  819,22KB ]
// [V] Part 1: [ 15.4ms |    1,60MB ] -> 48467607552
// [V] Part 2: [ 89.0ms |   10,38MB ] -> 1118870972
