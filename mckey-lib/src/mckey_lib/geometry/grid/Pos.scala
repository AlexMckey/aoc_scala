package mckey_lib.geometry.grid

import mckey_lib.{Neighbors, Pair}
import mckey_lib.ops.IntOps.{*<, +<, -<, gcd, posMod}
import mckey_lib.grid.Grid
import mckey_lib.parser.{Cursor, Parse, ParseError, SelfDelimited}
import mckey_lib.typeclasses.*
import mckey_lib.typeclasses.given

import scala.annotation.targetName
import scala.math.{atan2, sqrt, toDegrees}

/** A 2D position with integer coordinates.
  * Provides vector operations, distance calculations, and geometric transformations.
  * @param x x-coordinate
  * @param y y-coordinate
  */
final case class Pos(x: Int = 0, y: Int = 0):
  override def toString: String = s"($x,$y)"

  /** Returns the position as a tuple (x, y). */
  inline def pair: (Int, Int) = x -> y

  /** Manhattan distance from origin (|x| + |y|). */
  def magnitude: Long = Pos.absLong(x) + Pos.absLong(y)

  /** Absolute value of both coordinates. */
  def abs: Pos = Pos(x.abs, y.abs)

  /** Sign of each coordinate (-1, 0, or 1). */
  def sign: Pos = Pos(x.sign, y.sign)

  /** Negates both coordinates. */
  def unary_- : Pos = Pos(-x, -y)

  /** Scalar multiplication (silent Int wraparound). Prefer [[*!]] when overflow must fail. */
  infix def *(k: Int): Pos = Pos(x * k, y * k)

  /** Scalar division. */
  infix def /(k: Int): Pos =
    require(k != 0, s"Division by zero: $this / $k")
    Pos(x / k, y / k)

  /** Vector addition (silent Int wraparound). Prefer [[+!]] when overflow must fail. */
  infix def +(other: Pos): Pos = Pos(x + other.x, y + other.y)

  /** Vector subtraction (silent Int wraparound). Prefer [[-!]] when overflow must fail. */
  infix def -(other: Pos): Pos = Pos(x - other.x, y - other.y)

  /** Checked vector addition; throws [[ArithmeticException]] on overflow. */
  infix def +!(other: Pos): Pos =
    Pos(Math.addExact(x, other.x), Math.addExact(y, other.y))

  /** Checked vector subtraction; throws [[ArithmeticException]] on overflow. */
  infix def -!(other: Pos): Pos =
    Pos(Math.subtractExact(x, other.x), Math.subtractExact(y, other.y))

  /** Checked scalar multiplication; throws [[ArithmeticException]] on overflow. */
  infix def *!(k: Int): Pos =
    Pos(Math.multiplyExact(x, k), Math.multiplyExact(y, k))

  /** Positive modulo (always returns non-negative result). */
  infix def %%(other: Pos): Pos =
    require(other.x > 0 && other.y > 0, s"Modulo by invalid dimensions: $this %% $other")
    Pos(posMod(x, other.x), posMod(y, other.y))

  /** Positive modulo by grid dimensions, useful for wrapping coordinates on toroidal grids. */
  infix def %%(grid: Grid[?]): Pos =
    require(grid.width > 0 && grid.height > 0, s"Modulo by invalid grid size: ${grid.width}x${grid.height}")
    Pos(posMod(x, grid.width), posMod(y, grid.height))

  /** Checks if this position is within bounds (0 <= x < other.x, 0 <= y < other.y). */
  def >=<(other: Pos): Boolean = x >= 0 && x < other.x && y >= 0 && y < other.y

  /** Checks if this position is within box bounds (inclusive). */
  def >=<(box: Box): Boolean = box.contains(this)

  /** Manhattan distance to another position. */
  def |-|(other: Pos): Long = (other.x -< x).abs + (other.y -< y).abs

  /** Component-wise minimum. */
  infix def min(other: Pos): Pos = Pos(x min other.x, y min other.y)

  /** Component-wise maximum. */
  infix def max(other: Pos): Pos = Pos(x max other.x, y max other.y)

  /** Product of coordinates (as Long to avoid overflow). */
  def product: Long = x *< y

  /** Dot product with another position. */
  infix def dot(o: Pos): Long = x *< o.x + y *< o.y

  /** Cross product with another position (2D analog of 3D cross product). */
  infix def cross(o: Pos): Long = x *< o.y - y *< o.x

  /** Manhattan distance to another position (default to origin). */
  infix def manhattanDistance(p: Pos = Pos.Zero): Long =
    (x -< p.x).abs + (y -< p.y).abs

  /** Chebyshev distance (king-move / 8-neighbor metric), default to origin. */
  infix def chebyshevDistance(p: Pos = Pos.Zero): Long =
    (x -< p.x).abs max (y -< p.y).abs

  /** Squared Euclidean distance (no floating point). */
  def squaredDistanceTo(p: Pos = Pos.Zero): Long =
    val dx = x -< p.x
    val dy = y -< p.y
    Math.addExact(Math.multiplyExact(dx, dx), Math.multiplyExact(dy, dy))

  /** Angle in degrees to another position (default to origin). */
  def angle(p: Pos = Pos.Zero): Double =
    val dx = p.x.toDouble - x.toDouble
    val dy = p.y.toDouble - y.toDouble
    toDegrees(atan2(dy, dx))

  /** Euclidean distance to another position (default to origin). */
  def distanceTo(p: Pos = Pos.Zero): Double =
    val dx = p.x.toDouble - x.toDouble
    val dy = p.y.toDouble - y.toDouble
    sqrt(1.0 * dx * dx + 1.0 * dy * dy)

  /** Swaps x and y coordinates. */
  def swap: Pos = Pos(y, x)

  /** Rotates 90 degrees left in grid coordinates, where y grows downward.
    * This is the AoC default: N.rotL == W. Use rotLMath for Cartesian coordinates.
    */
  def rotL: Pos = Pos(y, -x)

  /** Rotates 90 degrees right in grid coordinates, where y grows downward.
    * This is the AoC default: N.rotR == E. Use rotRMath for Cartesian coordinates.
    */
  def rotR: Pos = Pos(-y, x)

  /** Rotates 90 degrees counter-clockwise in Cartesian coordinates, where y grows upward. */
  def rotLMath: Pos = Pos(-y, x)

  /** Rotates 90 degrees clockwise in Cartesian coordinates, where y grows upward. */
  def rotRMath: Pos = Pos(y, -x)

  /** Flips both coordinates (negation). */
  def flip: Pos = Pos(-x, -y)

  /** Flips X coordinates. */
  def flipX: Pos = Pos(-x, y)

  /** Flips Y coordinates. */
  def flipY: Pos = Pos(x, -y)

  /** Alias for rotL (counter-clockwise). */
  inline def ccw: Pos = rotL

  /** Alias for rotR (clockwise). */
  inline def cw: Pos = rotR

  /** Rotates counter-clockwise cnt times. */
  def rotL(cnt: Int): Pos =
    posMod(cnt, 4) match
      case 0 => this
      case 1 => rotL
      case 2 => flip
      case 3 => rotR

  /** Rotates clockwise cnt times. */
  def rotR(cnt: Int): Pos =
    posMod(cnt, 4) match
      case 0 => this
      case 1 => rotR
      case 2 => flip
      case 3 => rotL

  // ============================================================================
  // INTEGRATION WITH OPAQUE DIR (NO ERASURE CONFLICTS)
  // ============================================================================
  /** Converts this position to a Dir (normalizes to 8 directions). */
  inline def asDir: Dir = Dir(this)

  /** Moves this position by a direction. */
  inline def toDir(d: Dir): Pos = Pos(x + d.offset.x, y + d.offset.y)

  /** Alias for toDir. */
  inline def ~(d: Dir): Pos = this.toDir(d)

  /** Moves this position by a direction cnt times. */
  def toDir(d: Dir, cnt: Int): Pos = Pos(x + d.offset.x * cnt, y + d.offset.y * cnt)

  /** Infinite ray starting from this position in direction d. */
  def goDir(d: Dir): Iterator[Pos] =
    require(!d.isStand, s"Cannot build ray for Stand direction from $this")
    Iterator.iterate(this)(_.toDir(d))

  /** Alias for goDir. */
  inline def ~~(d: Dir): Iterator[Pos] = goDir(d)

  /** Manhattan path to destination (decomposes diagonal into axis moves). */
  def manhattanMovesTo(to: Pos): Vector[Dir] = Dir((to - this).sign).simplify

  /** Alias for manhattanMovesTo. */
  infix def +->(to: Pos): Vector[Dir] = this.manhattanMovesTo(to)

  // Rays and trajectories
  /** Iterator from this position to destination (inclusive). */
  infix def toPos(dest: Pos): Iterator[Pos] = Pos.latticeLine(this, dest)

  /** Iterator from this position to destination (exclusive). */
  infix def untilPos(dest: Pos): Iterator[Pos] =
    Pos.latticeLine(this, dest, includeEnd = false)

  // ============================================================================
  // NEIGHBOR OPTIMIZATION (ZERO-ALLOCATION FOR HOT BFS LOOPS)
  // ============================================================================

  /** Fast search for 4 orthogonal neighbors without allocating extra iterators */
  def nearAxis: Vector[Pos] = Vector(
    Pos(x, y - 1), Pos(x + 1, y), Pos(x, y + 1), Pos(x - 1, y)
  )

  /** Search for 4 diagonal neighbors. */
  def nearDiag: Vector[Pos] = Vector(
    Pos(x + 1, y - 1), Pos(x + 1, y + 1), Pos(x - 1, y + 1), Pos(x - 1, y - 1)
  )

  /** Search for all 8 neighbors around the point. */
  def nearAll: Vector[Pos] = Vector(
    Pos(x, y - 1), Pos(x + 1, y - 1), Pos(x + 1, y), Pos(x + 1, y + 1),
    Pos(x, y + 1), Pos(x - 1, y + 1), Pos(x - 1, y), Pos(x - 1, y - 1)
  )

  /** Returns this position plus all 8 neighbors. */
  def allArea: Vector[Pos] = this +: nearAll

  /** Checks if this position is in a set. */
  infix def in(s: Set[Pos]): Boolean = s.contains(this)

  /** Checks if this position is NOT in a set. */
  infix def notIn(s: Set[Pos]): Boolean = !s.contains(this)

/** Companion utilities for parsing positions, neighbor functions, and grid line tracing. */
object Pos:
  /** The origin position (0, 0). */
  val Zero: Pos = Pos()

  /** Alias for Zero. */
  val Start: Pos = Zero

  /** Alias for Zero. */
  val Origin: Pos = Zero

  private inline def absLong(n: Int): Long =
    if n == Int.MinValue then Int.MaxValue +< 1 else n.abs.toLong

  given posParse: Parse[Pos] with
    def parseFrom(c: Cursor): Either[ParseError, Pos] =
      val paren = c.startsWith("(")
      if paren then
        c.advance(1)
        c.skipHSpace()
      for
        x <- summon[Parse[Int]].parseFrom(c)
        _ <-
          c.skipHSpace()
          if c.startsWith(",") || c.startsWith(";") then
            c.advance(1)
            c.skipHSpace()
            Right(())
          else Right(())
        y <- summon[Parse[Int]].parseFrom(c)
        _ <-
          if paren then
            c.skipHSpace()
            c.expectLiteral(")")
          else Right(())
      yield Pos(x, y)

  given SelfDelimited[Pos] = SelfDelimited.instance

  /** Extracts a Pos from "x,y", "x y", "x;y", "(x,y)", or "(x;y)" strings. */
  def unapply(s: String): Option[Pos] =
    summon[Parse[Pos]].parse(s.trim).toOption

  /** Builds a neighbor function from the supplied directions and an optional edge filter. */
  def near(dirs: Seq[Dir])(f: (Pos, Pos) => Boolean = (_, _) => true): Neighbors[Pos] =
    (p: Pos) => dirs.map(d => p + d).filter(f(p, _))

  /** Computes the smallest Box containing all supplied positions. */
  def boundingBox(xs: IterableOnce[Pos]): Box = Box.bounding(xs)

  /** Absolute integer polygon area via the shoelace formula.
    *
    * Vertices should be ordered along the boundary (CW or CCW). Requires an
    * integer area; use [[shoelace2]] for polygons with half-integer area.
    */
  def shoelace(points: Vector[Pos]): Long =
    val doubledArea = shoelace2(points)
    require(doubledArea % 2L == 0L, s"Polygon area is not an integer: $doubledArea/2")
    doubledArea / 2L

  /** Doubled absolute shoelace area (always an integer for lattice polygons). */
  def shoelace2(points: Vector[Pos]): Long =
    if points.size < 3 then 0L
    else
      var sum = 0L
      var i = 0
      while i < points.size do
        val cur = points(i)
        val next = points((i + 1) % points.size)
        sum = Math.addExact(sum, cur.cross(next))
        i += 1
      Math.abs(sum)

  /** Doubled area from Pick's theorem: `2 * interior + boundary - 2`. */
  def picks2(interior: Long, boundary: Long): Long =
    Math.subtractExact(Math.addExact(Math.multiplyExact(interior, 2L), boundary), 2L)

  /** Integer area from Pick's theorem. Use [[picks2]] for half-integer areas. */
  def picks(interior: Long, boundary: Long): Long =
    val doubledArea = picks2(interior, boundary)
    require(doubledArea % 2L == 0L, s"Pick's theorem gives a non-integer area: $doubledArea/2")
    doubledArea / 2L

  /** Walks `count` steps from start in one direction, excluding the start position. */
  def walk(start: Pos, dir: Dir, count: Int): Iterator[Pos] =
    require(count >= 0, s"Walk step count must be non-negative, got $count")
    Iterator.iterate(start.toDir(dir))(_.toDir(dir)).take(count)

  /** Walks a route from start, excluding the start position and yielding every visited step. */
  def walk(start: Pos, moves: IterableOnce[(Dir, Int)]): Iterator[Pos] =
    moves.iterator
      .flatMap: (dir, count) =>
        require(count >= 0, s"Walk step count must be non-negative, got $count")
        Iterator.fill(count)(dir)
      .scanLeft(start)((pos, dir) => pos.toDir(dir))
      .drop(1)

  /** Walks `count` steps from start in one direction, including the start position. */
  def walkFrom(start: Pos, dir: Dir, count: Int): Iterator[Pos] =
    Iterator.single(start) ++ walk(start, dir, count)

  /** Walks a route from start, including the start position. */
  def walkFrom(start: Pos, moves: IterableOnce[(Dir, Int)]): Iterator[Pos] =
    Iterator.single(start) ++ walk(start, moves)

  /** Enumerates every lattice point on the segment using its greatest common divisor step. */
  def latticeLine(a: Pos, b: Pos, includeEnd: Boolean = true): Iterator[Pos] =
    val delta = b - a
    if delta == Zero then
      if includeEnd then Iterator.single(a) else Iterator.empty
    else
      val steps = (delta.x gcd delta.y).abs
      val step = delta / steps
      Iterator.iterate(a)(_ + step).take(if includeEnd then steps + 1 else steps)

  /** Returns a rasterized Bresenham line from a to b, including both endpoints. */
  def bresenhamLine(a: Pos, b: Pos): Iterator[Pos] =
    new Iterator[Pos]:
      private var x0 = a.x
      private var y0 = a.y
      private val x1 = b.x
      private val y1 = b.y
      private val dx = (x1 - x0).abs
      private val dy = -(y1 - y0).abs
      private val sx = if x0 < x1 then 1 else -1
      private val sy = if y0 < y1 then 1 else -1
      private var err = dx + dy
      private var done = false
      override def hasNext: Boolean = !done
      override def next(): Pos =
        val current = Pos(x0, y0)
        if x0 == x1 && y0 == y1 then
          done = true
        else
          val e2 = 2 * err
          if e2 >= dy then
            err += dy
            x0 += sx
          if e2 <= dx then
            err += dx
            y0 += sy
        current

  def allTransformations: List[Pos => Pos] =
    val rots = List(0,1,2,3).map(i => (p: Pos) => p.rotL(i))
    rots ++ rots.map(_.andThen(_.flipX))

  extension (p: Pos)
    /** Moves a position by one direction step. */
    @targetName("plusDir")
    def +(d: Dir): Pos = p.toDir(d)

    /** Moves a position by the opposite of one direction step. */
    @targetName("minusDir")
    def -(d: Dir): Pos = Pos(p.x - d.offset.x, p.y - d.offset.y)

extension (p: Pair[Int])
  /** Converts an Int pair to Pos, interpreting the pair as (x, y). */
  def asPos: Pos = Pos(p(0), p(1))

extension (points: Vector[Pos])
  /** Absolute lattice polygon area via shoelace. */
  def polygonArea: Long = Pos.shoelace(points)

  /** Doubled absolute shoelace area. */
  def polygonArea2: Long = Pos.shoelace2(points)

/** Ordering for row-major traversal: y first, then x. */
given posOrdering: Ordering[Pos] = Ordering.by(p => (p.y, p.x)) // Row-major order: y, then x.
