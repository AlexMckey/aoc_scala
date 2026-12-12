package mckey_lib.geometry.grid

import mckey_lib.ops.IntOps.%%
import mckey_lib.parser.{Cursor, Parse, ParseError, SelfDelimited}

/** Normalized 2D direction backed by a Pos with coordinates in -1..1.
  * Direction rotations use grid coordinates by default, where y grows downward.
  */
opaque type Dir = Pos

/** Direction constants, parsers, ordering, and rotation syntax. */
object Dir:
  /** No movement direction. */
  val Stand: Dir = Pos( 0,  0)
  /** North/up in grid coordinates. */
  val N: Dir     = Pos( 0, -1)
  /** North-east/up-right in grid coordinates. */
  val NE: Dir    = Pos( 1, -1)
  /** East/right in grid coordinates. */
  val E: Dir     = Pos( 1,  0)
  /** South-east/down-right in grid coordinates. */
  val SE: Dir    = Pos( 1,  1)
  /** South/down in grid coordinates. */
  val S: Dir     = Pos( 0,  1)
  /** South-west/down-left in grid coordinates. */
  val SW: Dir    = Pos(-1,  1)
  /** West/left in grid coordinates. */
  val W: Dir     = Pos(-1,  0)
  /** North-west/up-left in grid coordinates. */
  val NW: Dir    = Pos(-1, -1)

  // Stable values used for validation and ordering.
  /** All directions, including Stand, in stable ordering. */
  val values: Vector[Dir] = Vector(Stand, N, NE, E, SE, S, SW, W, NW)

  // Closed ring of eight moving directions, excluding Stand.
  private val Circle: Vector[Dir] = Vector(N, NE, E, SE, S, SW, W, NW)
  private val dirIndex: Map[Dir, Int] = Circle.zipWithIndex.toMap

  private lazy val posToDir: Map[Pos, Dir] = values.map(d => d.offset.sign -> d).toMap

  private lazy val charsToDir: Map[Char, Dir] = Map(
    "NU^" -> N, "SDv" -> S, "ER>" -> E, "WL<" -> W
  ).flatMap((str, dir) => str.map(_ -> dir))

  /** Normalizes any Pos vector to one of the 8 directions or Stand. */
  def apply(p: Pos): Dir = posToDir.getOrElse(p.sign, Stand)

  /** Direction from one position toward another, normalized to one step. */
  def between(from: Pos, to: Pos): Dir = apply(to - from)

  /** Parses a cardinal direction from a single character, if supported. */
  def fromCharOption(c: Char): Option[Dir] = charsToDir.get(c)

  /** Parses a cardinal direction from a single character, or throws for unknown input. */
  def fromChar(c: Char): Dir = fromCharOption(c).getOrElse:
      throw IllegalArgumentException(s"Unknown direction char: '$c'")

  /** One cardinal character: N/U/^, S/D/v, E/R/> or W/L/<. Starts at the current character. */
  given dirParse: Parse[Dir] with
    def parseFrom(c: Cursor): Either[ParseError, Dir] =
      if c.isEmpty then Left(c.error("expected direction"))
      else
        fromCharOption(c.charAt(0)) match
          case Some(dir) =>
            c.advance(1)
            Right(dir)
          case None =>
            Left(c.error(s"expected direction, got '${c.charAt(0)}'"))

  given SelfDelimited[Dir] = SelfDelimited.instance

  extension (c: Char)
    /** Cardinal grid direction: N/U/^, S/D/v, E/R/>, W/L/<. */
    def asGridDir: Dir = fromChar(c)

  /** Extracts a cardinal direction from the first character of a string. */
  def unapply(s: String): Option[Dir] = s.headOption.flatMap(charsToDir.get)

  /** Ordering that follows Dir.values. */
  given dirOrdering: Ordering[Dir] = Ordering.by(d => values.indexOf(d))

  /** Equality evidence for the opaque Dir type. */
  given dirCanEqual: CanEqual[Dir, Dir] = CanEqual.derived

  extension (d: Dir)
    /** Unit vector used internally to apply this direction to a position. */
    private[grid] inline def offset: Pos = d

    // Rotation indexes are defined strictly within the eight-direction ring.
    private inline def circleIndex: Int = Dir.dirIndex.getOrElse(d,
      throw IllegalArgumentException(s"Invalid Dir: ${d.offset}"))
    private inline def rotate(delta45: Int): Dir =
      if d == Stand then Stand else Dir.Circle((circleIndex + delta45) %% 8)

    // Index-based rotations.
    /** Rotates 45 degrees right in grid coordinates. */
    def rotR45: Dir = rotate(1)
    /** Rotates 45 degrees left in grid coordinates. */
    def rotL45: Dir = rotate(-1)
    /** Rotates 90 degrees right in grid coordinates. */
    def rotR: Dir = rotate(2)
    /** Rotates 90 degrees left in grid coordinates. */
    def rotL: Dir = rotate(-2)
    /** Rotates 180 degrees. */
    def flip: Dir = rotate(4)
    /** Rotates right by cnt quarter-turns in grid coordinates. */
    def rotR(cnt: Int): Dir = rotate(cnt * 2)
    /** Rotates left by cnt quarter-turns in grid coordinates. */
    def rotL(cnt: Int): Dir = rotate(-cnt * 2)

    /** Splits a diagonal direction into two axis directions; axis and Stand remain single-step. */
    def simplify: Vector[Dir] =
      if d.isDiag then
        Vector(Dir(Pos(0, d.offset.y)), Dir(Pos(d.offset.x, 0)))
      else
        Vector(d)

    /** True when this is Stand. */
    def isStand: Boolean = d == Stand
    /** True for N, E, S, or W. */
    def isAxis: Boolean  = d == N  || d == E  || d ==  S || d == W
    /** True for NE, SE, SW, or NW. */
    def isDiag: Boolean  = d == NE || d == SE || d == SW || d == NW

    /** Canonical name: Stand, N, NE, E, SE, S, SW, W, or NW.
      * Parser aliases such as `^` and `U` still name as `N`.
      */
    def name: String = d match
      case Stand => "Stand"
      case N     => "N"
      case NE    => "NE"
      case E     => "E"
      case SE    => "SE"
      case S     => "S"
      case SW    => "SW"
      case W     => "W"
      case NW    => "NW"
      case other => throw IllegalArgumentException(s"Invalid Dir: ${other.offset}")

/** Common direction groups for neighbor traversal. */
object Dirs:
  import Dir.*
  /** Cardinal directions in clockwise grid order. */
  val Axis: Vector[Dir] = Vector(N, E, S, W)
  /** Diagonal directions in clockwise grid order. */
  val Diag: Vector[Dir] = Vector(NE, SE, SW, NW)
  /** Axis directions followed by diagonal directions. */
  val All:  Vector[Dir] = Axis ++ Diag

extension (p: Pos3D)
  /** Moves a position by one 3D direction step. */
  def +(d: Dir3D): Pos3D = p + d.offset
  /** Moves a position by the opposite of one 3D direction step. */
  def -(d: Dir3D): Pos3D = p - d.offset

extension (d: Dir)
  /** Converts a grid direction to Cartesian/math orientation by flipping the y axis. */
  def gridToMath: Dir =
    d match
      case Dir.N  => Dir.S
      case Dir.S  => Dir.N
      case Dir.NE => Dir.SE
      case Dir.SE => Dir.NE
      case Dir.NW => Dir.SW
      case Dir.SW => Dir.NW
      case other  => other

  /** Converts a Cartesian/math direction to grid orientation by flipping the y axis. */
  def mathToGrid: Dir =
    d.gridToMath
