package mckey_lib.geometry.math

import mckey_lib.geometry.grid.Pos

import scala.math.{hypot, rint, round, signum}

/** A point or vector in continuous two-dimensional space. */
final case class Point(x: Double = 0.0, y: Double = 0.0):
  def unary_- : Point = Point(-x, -y)

  infix def +(other: Point): Point = Point(x + other.x, y + other.y)
  infix def -(other: Point): Point = Point(x - other.x, y - other.y)
  infix def *(factor: Double): Point = Point(x * factor, y * factor)

  infix def /(factor: Double): Point =
    require(factor != 0.0, s"Division by zero: $this / $factor")
    Point(x / factor, y / factor)

  infix def dot(other: Point): Double = x * other.x + y * other.y
  infix def cross(other: Point): Double = x * other.y - y * other.x

  def lengthSquared: Double = this dot this
  def length: Double = hypot(x, y)
  def distanceTo(other: Point): Double = (other - this).length
  def sign: Point = Point(signum(x), signum(y))

  def normalized: Option[Point] =
    val magnitude = length
    Option.when(magnitude.isFinite && magnitude > Point.DefaultEpsilon)(this / magnitude)

  infix def ~=(other: Point): Boolean = ~=(other, Point.DefaultEpsilon)

  def ~=(other: Point, epsilon: Double): Boolean =
    Point.validEpsilon(epsilon)
    (x - other.x).abs <= epsilon && (y - other.y).abs <= epsilon

  /** Converts this point only when both coordinates are finite, in Int range, and integral. */
  def toPosOption(epsilon: Double = Point.DefaultEpsilon): Option[Pos] =
    Point.validEpsilon(epsilon)
    for
      px <- Point.integralCoordinate(x, epsilon)
      py <- Point.integralCoordinate(y, epsilon)
    yield Pos(px, py)

  /** Rounds both coordinates to the nearest integers.
    *
    * Throws when a coordinate is not finite or the rounded value is outside Int range.
    */
  def roundToPos: Pos =
    Pos(Point.roundedCoordinate(x), Point.roundedCoordinate(y))

object Point:
  val Zero: Point = Point()
  val DefaultEpsilon: Double = 1e-9

  def from(pos: Pos): Point = Point(pos.x.toDouble, pos.y.toDouble)

  private[math] def validEpsilon(epsilon: Double): Unit =
    require(epsilon.isFinite && epsilon >= 0.0, s"Epsilon must be finite and non-negative: $epsilon")

  private def inIntRange(value: Double): Boolean =
    value >= Int.MinValue.toDouble && value <= Int.MaxValue.toDouble

  private def integralCoordinate(value: Double, epsilon: Double): Option[Int] =
    val nearest = rint(value)
    Option.when(value.isFinite && inIntRange(nearest) && (value - nearest).abs <= epsilon)(nearest.toInt)

  private def roundedCoordinate(value: Double): Int =
    require(value.isFinite, s"Cannot convert non-finite coordinate to Pos: $value")
    val rounded = round(value).toDouble
    require(inIntRange(rounded), s"Rounded coordinate is outside Int range: $value")
    rounded.toInt

extension (pos: Pos)
  def toPoint: Point = Point.from(pos)
