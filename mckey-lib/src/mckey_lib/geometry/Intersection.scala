package mckey_lib.geometry

/** Result of intersecting two geometric shapes.
  *
  * @tparam P point type used for a single-point intersection
  * @tparam S shape type used when the intersection has extent
  */
enum Intersection[+P, +S] derives CanEqual:
  case Disjoint
  case At(point: P)
  case Overlap(shape: S)
