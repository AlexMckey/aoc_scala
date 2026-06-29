package mckey_lib.geometry.math

/** A ray in continuous two-dimensional space. Direction is normalized on construction. */
final case class Ray private (origin: Point, direction: Point):
  def pointAt(t: Double): Point =
    require(t >= 0.0, s"Ray parameter must be non-negative: $t")
    origin + direction * t

  def contains(point: Point, epsilon: Double = Point.DefaultEpsilon): Boolean =
    Point.validEpsilon(epsilon)
    val offset = point - origin
    (offset cross direction).abs <= epsilon && (offset dot direction) >= -epsilon

  def closestPointTo(point: Point): Point =
    val t = (point - origin) dot direction
    if t <= 0.0 then origin else pointAt(t)

  def distanceTo(point: Point): Double = point.distanceTo(closestPointTo(point))

  def toLine: Line =
    Line.fromPointAndDirection(origin, direction).getOrElse {
      throw new IllegalStateException(s"Ray has invalid direction: $direction")
    }

object Ray:
  def from(origin: Point, direction: Point): Option[Ray] =
    direction.normalized.map(new Ray(origin, _))

  def through(origin: Point, anotherPoint: Point): Option[Ray] =
    from(origin, anotherPoint - origin)

  def unsafe(origin: Point, direction: Point): Ray =
    from(origin, direction).getOrElse {
      throw new IllegalArgumentException(s"Ray direction must be finite and non-zero: $direction")
    }
