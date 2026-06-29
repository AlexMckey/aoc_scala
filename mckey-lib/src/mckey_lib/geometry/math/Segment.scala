package mckey_lib.geometry.math

import mckey_lib.geometry.Intersection

/** A closed line segment in continuous two-dimensional space. */
final case class Segment(start: Point, end: Point):
  def direction: Point = end - start
  def isPoint: Boolean = start == end
  def length: Double = start.distanceTo(end)
  def midpoint: Point = (start + end) / 2.0
  def reversed: Segment = Segment(end, start)

  def pointAt(t: Double): Point = start + direction * t

  def contains(point: Point, epsilon: Double = Point.DefaultEpsilon): Boolean =
    Point.validEpsilon(epsilon)
    if isPoint then start.~=(point, epsilon)
    else
      val offset = point - start
      val crossTolerance = epsilon * direction.length.max(1.0)
      offset.cross(direction).abs <= crossTolerance &&
        (offset dot direction) >= -epsilon &&
        (offset dot direction) <= direction.lengthSquared + epsilon

  def closestPointTo(point: Point): Point =
    val lengthSquared = direction.lengthSquared
    if lengthSquared == 0.0 then start
    else
      val t = ((point - start) dot direction) / lengthSquared
      pointAt(t.max(0.0).min(1.0))

  def distanceTo(point: Point): Double = point.distanceTo(closestPointTo(point))

  def toLine: Option[Line] = Line.through(start, end)

  def intersect(
      other: Segment,
      epsilon: Double = Point.DefaultEpsilon
  ): Intersection[Point, Segment] =
    Point.validEpsilon(epsilon)
    val p = start
    val q = other.start
    val r = direction
    val s = other.direction
    val rLengthSquared = r.lengthSquared
    val sLengthSquared = s.lengthSquared

    if rLengthSquared <= epsilon * epsilon && sLengthSquared <= epsilon * epsilon then
      if p.~=(q, epsilon) then Intersection.At(p)
      else Intersection.Disjoint
    else if rLengthSquared <= epsilon * epsilon then
      if other.contains(p, epsilon) then Intersection.At(p)
      else Intersection.Disjoint
    else if sLengthSquared <= epsilon * epsilon then
      if contains(q, epsilon) then Intersection.At(q)
      else Intersection.Disjoint
    else
      val qMinusP = q - p
      val rCrossS = r cross s
      val crossTolerance = epsilon * r.length * s.length

      if rCrossS.abs <= crossTolerance then
        if (qMinusP cross r).abs > epsilon * r.length.max(1.0) then
          Intersection.Disjoint
        else
          val t0 = (qMinusP dot r) / rLengthSquared
          val t1 = t0 + (s dot r) / rLengthSquared
          val overlapStart = 0.0.max(t0.min(t1))
          val overlapEnd = 1.0.min(t0.max(t1))

          if overlapStart > overlapEnd + epsilon then Intersection.Disjoint
          else if (overlapStart - overlapEnd).abs <= epsilon then
            Intersection.At(pointAt((overlapStart + overlapEnd) / 2.0))
          else
            Intersection.Overlap(
              Segment(pointAt(overlapStart), pointAt(overlapEnd))
            )
      else
        val t = (qMinusP cross s) / rCrossS
        val u = (qMinusP cross r) / rCrossS
        if t >= -epsilon && t <= 1.0 + epsilon && u >= -epsilon && u <= 1.0 + epsilon then
          Intersection.At(pointAt(t.max(0.0).min(1.0)))
        else Intersection.Disjoint

  def intersect(line: Line): Intersection[Point, Segment] =
    intersect(line, Point.DefaultEpsilon)

  def intersect(line: Line, epsilon: Double): Intersection[Point, Segment] =
    Point.validEpsilon(epsilon)
    if isPoint then
      if line.contains(start, epsilon) then Intersection.At(start)
      else Intersection.Disjoint
    else
      toLine.get.intersect(line, epsilon) match
        case Intersection.Disjoint =>
          Intersection.Disjoint
        case Intersection.Overlap(_) =>
          Intersection.Overlap(this)
        case Intersection.At(point) =>
          if contains(point, epsilon) then Intersection.At(point)
          else Intersection.Disjoint
