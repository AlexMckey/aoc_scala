package mckey_lib.geometry.grid

import mckey_lib.geometry.Intersection
import mckey_lib.ops.IntOps.gcd
import mckey_lib.geometry.math.{
  Line,
  Point,
  toPoint
}

/** A closed segment between two integer positions. */
final case class Segment(start: Pos, end: Pos):
  def delta: Pos = end - start
  def isPoint: Boolean = start == end
  def reversed: Segment = Segment(end, start)

  /** Tests exact membership in the integer segment, independently of rasterization. */
  def contains(pos: Pos): Boolean =
    val dx = BigInt(end.x) - BigInt(start.x)
    val dy = BigInt(end.y) - BigInt(start.y)
    val px = BigInt(pos.x) - BigInt(start.x)
    val py = BigInt(pos.y) - BigInt(start.y)
    px * dy == py * dx &&
      pos.x >= start.x.min(end.x) && pos.x <= start.x.max(end.x) &&
      pos.y >= start.y.min(end.y) && pos.y <= start.y.max(end.y)

  /** Enumerates integer points that lie exactly on the segment. */
  def latticePoints: Iterator[Pos] = Pos.latticeLine(start, end)

  /** Rasterizes the segment using Bresenham's algorithm. */
  def rasterPoints: Iterator[Pos] = Pos.bresenhamLine(start, end)

  def latticeSteps: Int =
    if isPoint then 0
    else delta.x.gcd(delta.y).abs

  def length: Double = start.distanceTo(end)
  def manhattanLength: Long = start.manhattanDistance(end)
  def midpoint: Point = (start.toPoint + end.toPoint) / 2.0
  def midpointPos: Option[Pos] = midpoint.toPosOption()

  def toMathSegment: mckey_lib.geometry.math.Segment =
    mckey_lib.geometry.math.Segment(start.toPoint, end.toPoint)
  def toLine: Option[Line] = toMathSegment.toLine

  def intersect(
      other: Segment,
      epsilon: Double = Point.DefaultEpsilon
  ): Intersection[Pos, Segment] =
    toMathSegment.intersect(other.toMathSegment, epsilon) match
      case Intersection.Disjoint => Intersection.Disjoint
      case Intersection.At(point) =>
        point.toPosOption(epsilon)
          .filter(contains)
          .filter(other.contains)
          .map(Intersection.At.apply)
          .getOrElse(Intersection.Disjoint)
      case Intersection.Overlap(segment) =>
        (segment.start.toPosOption(epsilon), segment.end.toPosOption(epsilon)) match
          case (Some(overlapStart), Some(overlapEnd)) =>
            Intersection.Overlap(Segment(overlapStart, overlapEnd))
          case _ => Intersection.Disjoint

extension (lines: Iterable[Segment])
  def totalLength: Double = lines.iterator.map(_.length).sum

  def boundingBox: Box =
    Pos.boundingBox(lines.iterator.flatMap(line => Iterator(line.start, line.end)).toList)
