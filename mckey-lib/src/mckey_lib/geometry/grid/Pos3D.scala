package mckey_lib.geometry.grid

import mckey_lib.Neighbors
import mckey_lib.ops.IntOps.{*<, -<}
import mckey_lib.parser.{Cursor, Parse, ParseError, SelfDelimited}

/** A 3D position with integer coordinates. */
final case class Pos3D(x: Int = 0, y: Int = 0, z: Int = 0):
  override def toString: String = s"($x,$y,$z)"

  /** Returns the position as a tuple (x, y, z). */
  inline def tuple: (Int, Int, Int) = (x, y, z)

  /** Number of non-zero coordinates. */
  private[grid] inline def nonZeroCoordinates: Int =
    (if x == 0 then 0 else 1) + (if y == 0 then 0 else 1) + (if z == 0 then 0 else 1)

  /** Manhattan distance from the origin. */
  def magnitude: Long = Pos3D.absLong(x) + Pos3D.absLong(y) + Pos3D.absLong(z)

  /** Absolute value of all coordinates. */
  def abs: Pos3D = Pos3D(x.abs, y.abs, z.abs)

  /** Sign of each coordinate (-1, 0, or 1). */
  def sign: Pos3D = Pos3D(x.sign, y.sign, z.sign)

  /** Negates all coordinates. */
  def unary_- : Pos3D = Pos3D(-x, -y, -z)

  /** Scalar multiplication. */
  infix def *(k: Int): Pos3D = Pos3D(x * k, y * k, z * k)

  /** Scalar division. */
  infix def /(k: Int): Pos3D =
    require(k != 0, s"Division by zero: $this / $k")
    Pos3D(x / k, y / k, z / k)

  /** Vector addition (silent Int wraparound). Prefer [[+!]] when overflow must fail. */
  infix def +(other: Pos3D): Pos3D = Pos3D(x + other.x, y + other.y, z + other.z)

  /** Vector subtraction (silent Int wraparound). Prefer [[-!]] when overflow must fail. */
  infix def -(other: Pos3D): Pos3D = Pos3D(x - other.x, y - other.y, z - other.z)

  /** Checked vector addition; throws [[ArithmeticException]] on overflow. */
  infix def +!(other: Pos3D): Pos3D =
    Pos3D(Math.addExact(x, other.x), Math.addExact(y, other.y), Math.addExact(z, other.z))

  /** Checked vector subtraction; throws [[ArithmeticException]] on overflow. */
  infix def -!(other: Pos3D): Pos3D =
    Pos3D(
      Math.subtractExact(x, other.x),
      Math.subtractExact(y, other.y),
      Math.subtractExact(z, other.z)
    )

  /** Checked scalar multiplication; throws [[ArithmeticException]] on overflow. */
  infix def *!(k: Int): Pos3D =
    Pos3D(Math.multiplyExact(x, k), Math.multiplyExact(y, k), Math.multiplyExact(z, k))

  /** Manhattan distance to another position. */
  def |-|(other: Pos3D): Long =
    (other.x -< x).abs + (other.y -< y).abs + (other.z -< z).abs

  /** Chebyshev distance (max-norm) to another position. */
  infix def chebyshevDistance(other: Pos3D): Long =
    (other.x -< x).abs max (other.y -< y).abs max (other.z -< z).abs

  /** Squared Euclidean distance to another position. */
  def <->(other: Pos3D): Long =
    val dx = other.x -< x
    val dy = other.y -< y
    val dz = other.z -< z
    Math.addExact(Math.addExact(Math.multiplyExact(dx, dx), Math.multiplyExact(dy, dy)), Math.multiplyExact(dz, dz))

  /** Component-wise minimum. */
  infix def min(other: Pos3D): Pos3D =
    Pos3D(x min other.x, y min other.y, z min other.z)

  /** Component-wise maximum. */
  infix def max(other: Pos3D): Pos3D =
    Pos3D(x max other.x, y max other.y, z max other.z)

  /** Product of coordinates. */
  def product: Long = Math.multiplyExact(x *< y, z.toLong)

  /** Dot product with another position. */
  infix def dot(other: Pos3D): Long =
    Math.addExact(Math.addExact(x *< other.x, y *< other.y), z *< other.z)

  /** Cross product with another position. */
  infix def cross(other: Pos3D): Pos3D =
    Pos3D(
      Math.subtractExact(Math.multiplyExact(y, other.z), Math.multiplyExact(z, other.y)),
      Math.subtractExact(Math.multiplyExact(z, other.x), Math.multiplyExact(x, other.z)),
      Math.subtractExact(Math.multiplyExact(x, other.y), Math.multiplyExact(y, other.x))
    )

  /** Converts this position to a normalized Dir3D. */
  inline def asDir: Dir3D = Dir3D(this)

  /** Moves this position by a direction cnt times. */
  def toDir(d: Dir3D, cnt: Int = 1): Pos3D = this + d.offset * cnt

  /** Infinite ray starting from this position in direction d. */
  def goDir(d: Dir3D): Iterator[Pos3D] =
    require(!d.isStand, s"Cannot build ray for Stand direction from $this")
    Iterator.iterate(this)(_.toDir(d))

  /** Six axis-aligned neighbors. */
  def nearAxis: Vector[Pos3D] = Dirs3D.Axis.map(this + _)

  /** All 26 adjacent neighbors. */
  def nearAll: Vector[Pos3D] = Dirs3D.All.map(this + _)

  /** Rotates 90 degrees around the x axis. */
  def roll: Pos3D = Pos3D(x, z, -y)

  /** Rotates 90 degrees around the z axis. */
  def turn: Pos3D = Pos3D(-y, x, z)

  /** All 24 axis-aligned orientations of this vector. */
  def rotations: Vector[Pos3D] =
    (0 to 23).scanLeft(this): (p, i) =>
      if i == 12 then p.roll.turn.roll.roll
      else if i % 4 == 0 then p.roll
      else p.turn
    .tail.toVector

object Pos3D:
  val Zero: Pos3D = Pos3D()
  val Start: Pos3D = Zero
  val Origin: Pos3D = Zero

  private inline def absLong(n: Int): Long =
    if n == Int.MinValue then Int.MaxValue.toLong + 1L else n.abs.toLong

  given pos3DParse: Parse[Pos3D] with
    def parseFrom(c: Cursor): Either[ParseError, Pos3D] =
      val paren = c.startsWith("(")
      if paren then
        c.advance(1)
        c.skipHSpace()
      for
        x <- summon[Parse[Int]].parseFrom(c)
        _ <- expectSep(c)
        y <- summon[Parse[Int]].parseFrom(c)
        _ <- expectSep(c)
        z <- summon[Parse[Int]].parseFrom(c)
        _ <-
          if paren then
            c.skipHSpace()
            c.expectLiteral(")")
          else Right(())
      yield Pos3D(x, y, z)

  given SelfDelimited[Pos3D] = SelfDelimited.instance

  private def expectSep(c: Cursor): Either[ParseError, Unit] =
    c.skipHSpace()
    if c.startsWith(",") || c.startsWith(";") then
      c.advance(1)
      c.skipHSpace()
      Right(())
    else Left(c.error("expected ',' or ';' in Pos3D"))

  /** Extracts a Pos3D from comma- or semicolon-separated coordinates. */
  def unapply(s: String): Option[Pos3D] =
    summon[Parse[Pos3D]].parse(s.trim).toOption

  /** Builds a neighbor function from the supplied directions and an optional edge filter. */
  def near(dirs: Seq[Dir3D])(f: (Pos3D, Pos3D) => Boolean = (_, _) => true): Neighbors[Pos3D] =
    (p: Pos3D) => dirs.map(p + _).filter(f(p, _))

given pos3DOrdering: Ordering[Pos3D] = Ordering.by(_.tuple)
