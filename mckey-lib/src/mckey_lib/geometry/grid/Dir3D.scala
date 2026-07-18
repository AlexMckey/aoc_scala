package mckey_lib.geometry.grid

/** Normalized 3D direction backed by a Pos3D with coordinates in -1..1. */
opaque type Dir3D = Pos3D

/** Direction constants, normalization, and basic direction syntax. */
object Dir3D:
  /** No movement direction. */
  val Stand: Dir3D = Pos3D.Zero
  /** North/up on the xy grid plane. */
  val N: Dir3D = Pos3D(0, -1, 0)
  /** East/right on the xy grid plane. */
  val E: Dir3D = Pos3D(1, 0, 0)
  /** South/down on the xy grid plane. */
  val S: Dir3D = Pos3D(0, 1, 0)
  /** West/left on the xy grid plane. */
  val W: Dir3D = Pos3D(-1, 0, 0)
  /** Forward along the negative z axis. */
  val F: Dir3D = Pos3D(0, 0, -1)
  /** Backward along the positive z axis. */
  val B: Dir3D = Pos3D(0, 0, 1)

  /** Compatibility aliases for the previous enum names. */
  val Up3D: Dir3D = N
  val Right3D: Dir3D = E
  val Down3D: Dir3D = S
  val Left3D: Dir3D = W
  val Forward3D: Dir3D = F
  val Backward3D: Dir3D = B

  /** All normalized directions, including Stand, in stable lexicographic order. */
  val values: Vector[Dir3D] =
    (for
      z <- -1 to 1
      y <- -1 to 1
      x <- -1 to 1
    yield Pos3D(x, y, z): Dir3D).toVector

  /** Normalizes any Pos3D vector to one of the 26 directions or Stand. */
  def apply(p: Pos3D): Dir3D = p.sign

  /** Direction from one position toward another, normalized to one step. */
  def between(from: Pos3D, to: Pos3D): Dir3D = apply(to - from)

  /** Ordering that follows Dir3D.values. */
  given dir3DOrdering: Ordering[Dir3D] = Ordering.by(_.offset)

  /** Equality evidence for the opaque Dir3D type. */
  given dir3DCanEqual: CanEqual[Dir3D, Dir3D] = CanEqual.derived

  extension (d: Dir3D)
    /** Unit vector used internally to apply this direction to a position. */
    private[grid] inline def offset: Pos3D = d

    /** Returns the opposite direction. */
    def flip: Dir3D = Dir3D(-d.offset)

    /** Splits a direction into its non-zero axis components. */
    def simplify: Vector[Dir3D] =
      Vector(
        Option.when(d.offset.x != 0)(Dir3D(Pos3D(d.offset.x, 0, 0))),
        Option.when(d.offset.y != 0)(Dir3D(Pos3D(0, d.offset.y, 0))),
        Option.when(d.offset.z != 0)(Dir3D(Pos3D(0, 0, d.offset.z)))
      ).flatten

    /** True when this is Stand. */
    def isStand: Boolean = d == Stand

    /** True when exactly one coordinate is non-zero. */
    def isAxis: Boolean = d.offset.nonZeroCoordinates == 1

    /** True when two or three coordinates are non-zero. */
    def isDiag: Boolean = d.offset.nonZeroCoordinates >= 2

/** Common direction groups for 3D neighbor traversal. */
object Dirs3D:
  import Dir3D.*

  /** Six axis-aligned directions. */
  val Axis: Vector[Dir3D] = Vector(N, E, S, W, F, B)

  /** Twenty edge- and corner-diagonal directions. */
  val Diag: Vector[Dir3D] = Dir3D.values.filter(_.isDiag)

  /** All 26 movement directions. */
  val All: Vector[Dir3D] = Axis ++ Diag
