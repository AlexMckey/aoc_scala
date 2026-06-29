package mckey_lib.geometry.math

import mckey_lib.geometry.Intersection

import scala.math.hypot

/** An infinite line represented by the normalized equation `a*x + b*y + c = 0`. */
final case class Line private (a: Double, b: Double, c: Double):
  def contains(point: Point, epsilon: Double = Point.DefaultEpsilon): Boolean =
    Point.validEpsilon(epsilon)
    (a * point.x + b * point.y + c).abs <= epsilon

  def signedDistanceTo(point: Point): Double = a * point.x + b * point.y + c
  def distanceTo(point: Point): Double = signedDistanceTo(point).abs

  def closestPointTo(point: Point): Point =
    point - Point(a, b) * signedDistanceTo(point)

  def isParallelTo(other: Line, epsilon: Double = Point.DefaultEpsilon): Boolean =
    Point.validEpsilon(epsilon)
    (a * other.b - b * other.a).abs <= epsilon

  def isPerpendicularTo(other: Line, epsilon: Double = Point.DefaultEpsilon): Boolean =
    Point.validEpsilon(epsilon)
    (a * other.a + b * other.b).abs <= epsilon

  def intersect(
      other: Line,
      epsilon: Double = Point.DefaultEpsilon
  ): Intersection[Point, Line] =
    Point.validEpsilon(epsilon)
    val determinant = a * other.b - other.a * b
    if determinant.abs <= epsilon then
      if contains(other.closestPointTo(Point.Zero), epsilon) then Intersection.Overlap(this)
      else Intersection.Disjoint
    else
      val x = (b * other.c - other.b * c) / determinant
      val y = (c * other.a - other.c * a) / determinant
      Intersection.At(Point(x, y))

  def intersect(segment: Segment): Intersection[Point, Segment] =
    intersect(segment, Point.DefaultEpsilon)

  def intersect(segment: Segment, epsilon: Double): Intersection[Point, Segment] =
    segment.intersect(this, epsilon)

  def slope: Option[Double] =
    Option.unless(b.abs <= Point.DefaultEpsilon)(-a / b)

  def isVertical: Boolean = b.abs <= Point.DefaultEpsilon
  def isHorizontal: Boolean = a.abs <= Point.DefaultEpsilon

  def xAt(y: Double): Option[Double] =
    Option.unless(a.abs <= Point.DefaultEpsilon)(-(b * y + c) / a)

  def yAt(x: Double): Option[Double] =
    Option.unless(b.abs <= Point.DefaultEpsilon)(-(a * x + c) / b)

  def parallelThrough(point: Point): Line =
    Line.normalized(a, b, -(a * point.x + b * point.y))

  def perpendicularThrough(point: Point): Line =
    Line.normalized(b, -a, -(b * point.x - a * point.y))

object Line:
  def fromCoefficients(a: Double, b: Double, c: Double): Option[Line] =
    val magnitude = hypot(a, b)
    Option.when(a.isFinite && b.isFinite && c.isFinite && magnitude > Point.DefaultEpsilon) {
      normalized(a, b, c)
    }

  def through(first: Point, second: Point): Option[Line] =
    fromPointAndDirection(first, second - first)

  def fromPointAndDirection(point: Point, direction: Point): Option[Line] =
    fromCoefficients(
      -direction.y,
      direction.x,
      direction.y * point.x - direction.x * point.y
    )

  def unsafeThrough(first: Point, second: Point): Line =
    through(first, second).getOrElse {
      throw new IllegalArgumentException(s"Cannot define a line through identical points: $first")
    }

  def fromSlopeIntercept(slope: Double, intercept: Double): Line =
    fromCoefficients(slope, -1.0, intercept).getOrElse {
      throw new IllegalArgumentException(s"Invalid slope-intercept line: slope=$slope, intercept=$intercept")
    }

  def horizontal(y: Double): Line =
    fromCoefficients(0.0, 1.0, -y).getOrElse {
      throw new IllegalArgumentException(s"Invalid horizontal coordinate: $y")
    }

  def vertical(x: Double): Line =
    fromCoefficients(1.0, 0.0, -x).getOrElse {
      throw new IllegalArgumentException(s"Invalid vertical coordinate: $x")
    }

  private[math] def normalized(a: Double, b: Double, c: Double): Line =
    val magnitude = hypot(a, b)
    val sign =
      if a < -Point.DefaultEpsilon || (a.abs <= Point.DefaultEpsilon && b < 0.0) then -1.0
      else 1.0
    new Line(sign * a / magnitude, sign * b / magnitude, sign * c / magnitude)
