package mckey_lib.grid

import mckey_lib.geometry.grid.{Box, Dir, Pos}
import mckey_lib.Neighbors
import mckey_lib.parser.Parse

/** A sparse grid backed by Map[Pos, A].
  *
  * Unlike Grid[A] which uses a dense Vector[A], MapGrid can efficiently represent
  * grids with holes, arbitrary bounds, and support position-transforming operations.
  */
final class MapGrid[A] private (
    private val cells: Map[Pos, A],
    val bounds: Box
) derives CanEqual:

  // ============================================================================
  // BASIC ACCESSORS
  // ============================================================================

  def isEmpty: Boolean = cells.isEmpty
  def nonEmpty: Boolean = cells.nonEmpty
  def size: Int = cells.size

  def get(pos: Pos): Option[A] = cells.get(pos)
  def apply(pos: Pos): A = cells(pos)
  def getOrElse[B >: A](pos: Pos, default: => B): B = cells.getOrElse(pos, default)

  /** True when `pos` is present in the sparse cell map (not merely inside [[bounds]]). */
  def contains(pos: Pos): Boolean = cells.contains(pos)

  /** Alias for [[contains]] — sparse “has this key”. */
  inline def hasCell(pos: Pos): Boolean = contains(pos)

  /** True when `pos` lies inside the geometric [[bounds]] rectangle (may still lack a cell). */
  def inBounds(pos: Pos): Boolean = bounds.contains(pos)

  // ============================================================================
  // ITERATORS
  // ============================================================================

  def iterator: Iterator[(Pos, A)] = cells.iterator
  def allPos: Iterator[Pos] = cells.keysIterator
  def values: Iterator[A] = cells.valuesIterator

  // ============================================================================
  // TRANSFORMATIONS (Position-Preserving)
  // ============================================================================

  def map[B](f: A => B): MapGrid[B] =
    if isEmpty then MapGrid.empty
    else MapGrid.fromMap(cells.map((pos, value) => pos -> f(value)), bounds)

  def mapWithPos[B](f: (Pos, A) => B): MapGrid[B] =
    if isEmpty then MapGrid.empty
    else MapGrid.fromMap(cells.map((pos, value) => pos -> f(pos, value)), bounds)

  def filter(pred: A => Boolean): MapGrid[A] =
    MapGrid.fromMap(cells.filter((_, value) => pred(value)))

  def filterWithPos(pred: (Pos, A) => Boolean): MapGrid[A] =
    MapGrid.fromMap(cells.filter((pos, value) => pred(pos, value)))

  def collect[B](pf: PartialFunction[A, B]): MapGrid[B] =
    MapGrid.fromMap(cells.collect { case (pos, value) if pf.isDefinedAt(value) => pos -> pf(value) })

  def collectWithPos[B](pf: PartialFunction[(Pos, A), B]): MapGrid[B] =
    MapGrid.fromMap(cells.collect { case (pos, value) if pf.isDefinedAt((pos, value)) => pos -> pf((pos, value)) })

  // ============================================================================
  // POSITION-TRANSFORMING OPERATIONS (Unique to MapGrid)
  // ============================================================================

  /** Transforms both position and value. Can map to arbitrary positions. */
  def mapWithPosToPos[B](f: (Pos, A) => (Pos, B)): MapGrid[B] =
    MapGrid.fromMap(cells.map((pos, value) => f(pos, value)))

  /** Filters and transforms in one step. */
  def collectWithPosToPos[B](pf: PartialFunction[(Pos, A), (Pos, B)]): MapGrid[B] =
    MapGrid.fromMap(cells.collect { case (pos, value) if pf.isDefinedAt((pos, value)) => pf((pos, value)) })

  /** Translates all positions by a delta. */
  def translate(delta: Pos): MapGrid[A] =
    MapGrid.fromMap(cells.map((pos, value) => (pos + delta) -> value))

  /** Rotates 90 degrees clockwise inside the current bounding box. */
  def rotCW: MapGrid[A] =
    bounds match
      case Box.Empty => this
      case b: Box.NonEmpty =>
        val height = b.height
        mapWithPosToPos { (pos, value) =>
          val rx = pos.x - b.bl.x
          val ry = pos.y - b.bl.y
          Pos(b.bl.x + (height - 1 - ry), b.bl.y + rx) -> value
        }

  /** Rotates 90 degrees counter-clockwise inside the current bounding box. */
  def rotCCW: MapGrid[A] =
    bounds match
      case Box.Empty => this
      case b: Box.NonEmpty =>
        val width = b.width
        mapWithPosToPos { (pos, value) =>
          val rx = pos.x - b.bl.x
          val ry = pos.y - b.bl.y
          Pos(b.bl.x + ry, b.bl.y + (width - 1 - rx)) -> value
        }

  /** Flips horizontally inside the current bounding box. */
  def flipX: MapGrid[A] =
    bounds match
      case Box.Empty => this
      case b: Box.NonEmpty =>
        val width = b.width
        mapWithPosToPos { (pos, value) =>
          val rx = pos.x - b.bl.x
          Pos(b.bl.x + (width - 1 - rx), pos.y) -> value
        }

  /** Flips vertically inside the current bounding box. */
  def flipY: MapGrid[A] =
    bounds match
      case Box.Empty => this
      case b: Box.NonEmpty =>
        val height = b.height
        mapWithPosToPos { (pos, value) =>
          val ry = pos.y - b.bl.y
          Pos(pos.x, b.bl.y + (height - 1 - ry)) -> value
        }

  /** Rotates 90 degrees clockwise around a center point. */
  def rotCWAround(center: Pos): MapGrid[A] =
    mapWithPosToPos { (pos, value) =>
      val rel = pos - center
      val rotated = Pos(-rel.y, rel.x)
      (rotated + center, value)
    }

  /** Rotates 90 degrees counter-clockwise around a center point. */
  def rotCCWAround(center: Pos): MapGrid[A] =
    mapWithPosToPos { (pos, value) =>
      val rel = pos - center
      val rotated = Pos(rel.y, -rel.x)
      (rotated + center, value)
    }

  /** Flips horizontally around a vertical axis at x. */
  def flipXAround(axisX: Int): MapGrid[A] =
    mapWithPosToPos { (pos, value) =>
      Pos(2 * axisX - pos.x, pos.y) -> value
    }

  /** Flips vertically around a horizontal axis at y. */
  def flipYAround(axisY: Int): MapGrid[A] =
    mapWithPosToPos { (pos, value) =>
      Pos(pos.x, 2 * axisY - pos.y) -> value
    }

  // ============================================================================
  // COMBINATIONS
  // ============================================================================

  /** Merges two grids. On conflict, the right grid's value wins. */
  def merge(other: MapGrid[A]): MapGrid[A] =
    MapGrid.fromMap(cells ++ other.cells)

  /** Merges with a conflict resolution function. */
  def mergeWith(other: MapGrid[A])(f: (A, A) => A): MapGrid[A] =
    val merged = other.cells.foldLeft(cells) { case (acc, (pos, value)) =>
      acc.get(pos) match
        case Some(existing) => acc.updated(pos, f(existing, value))
        case None => acc.updated(pos, value)
    }
    MapGrid.fromMap(merged)

  /** Union alias for merge. */
  def ++(other: MapGrid[A]): MapGrid[A] = merge(other)

  // ============================================================================
  // UPDATES
  // ============================================================================

  def updated(pos: Pos, value: A): MapGrid[A] =
    MapGrid.fromMap(cells.updated(pos, value))

  def updatedIfContains(pos: Pos, value: A): MapGrid[A] =
    if contains(pos) then updated(pos, value) else this

  def removed(pos: Pos): MapGrid[A] =
    MapGrid.fromMap(cells - pos)

  def updatedAll(entries: IterableOnce[(Pos, A)]): MapGrid[A] =
    MapGrid.fromMap(cells ++ entries)

  // ============================================================================
  // QUERIES
  // ============================================================================

  def count(pred: A => Boolean): Int = cells.values.count(pred)
  def countA[B >: A](value: B): Int = count(_ == value)
  def countWithPos(pred: (Pos, A) => Boolean): Int = cells.count((pos, value) => pred(pos, value))

  def posWhere(pred: A => Boolean): Option[Pos] =
    cells.find((_, value) => pred(value)).map(_._1)

  def posWhere(pred: (Pos, A) => Boolean): Option[Pos] =
    cells.find((pos, value) => pred(pos, value)).map(_._1)

  def allPosWhere(pred: A => Boolean): Iterator[Pos] =
    cells.filter((_, value) => pred(value)).keysIterator

  def allPosWhere(pred: (Pos, A) => Boolean): Iterator[Pos] =
    cells.filter((pos, value) => pred(pos, value)).keysIterator

  def posOf[B >: A](value: B): Option[Pos] =
    posWhere(_ == value)

  def allPosOf[B >: A](value: B): Iterator[Pos] =
    allPosWhere(_ == value)

  // ============================================================================
  // NEIGHBORS
  // ============================================================================

  def near(directions: Seq[Dir])(pred: (MapGrid[A], Pos, Pos) => Boolean = (_, _, _) => true): Neighbors[Pos] =
    pos => directions.map(d => pos.toDir(d)).filter(p => contains(p)).filter(next => pred(this, pos, next))

  // ============================================================================
  // CONVERSION
  // ============================================================================

  /** Converts to a dense Grid, filling missing values with the provided default. */
  def toGrid(fill: A): Grid[A] =
    if isEmpty then Grid.empty
    else
      bounds match
        case Box.Empty => Grid.empty
        case b: Box.NonEmpty =>
          Grid.tabulate(b.width, b.height): pos =>
            cells.getOrElse(Pos(b.bl.x + pos.x, b.bl.y + pos.y), fill)

  def mkString(cellSep: String = "", rowSep: String = "\n"): String =
    renderWithMissing(_.toString, " ", cellSep, rowSep)

  def renderWithMissing(
      show: A => String,
      missing: String,
      cellSep: String = "",
      rowSep: String = "\n"
  ): String =
    bounds match
      case Box.Empty => ""
      case b: Box.NonEmpty =>
        (b.bl.y to b.ur.y).map: y =>
          (b.bl.x to b.ur.x).map: x =>
            cells.get(Pos(x, y)).fold(missing)(show)
          .mkString(cellSep)
        .mkString(rowSep)

  def render(show: A => String, cellSep: String = "", rowSep: String = "\n"): String =
    bounds match
      case Box.Empty => ""
      case b: Box.NonEmpty =>
        (b.bl.y to b.ur.y).map: y =>
          (b.bl.x to b.ur.x).map: x =>
            cells.get(Pos(x, y)) match
              case Some(value) => show(value)
              case None => throw new java.util.NoSuchElementException(s"No value at ($x,$y)")
          .mkString(cellSep)
        .mkString(rowSep)

  def renderWithDefault(fill: A)(show: A => String, cellSep: String = "", rowSep: String = "\n"): String =
    bounds match
      case Box.Empty => ""
      case b: Box.NonEmpty =>
        (b.bl.y to b.ur.y).map: y =>
          (b.bl.x to b.ur.x).map: x =>
            show(cells.getOrElse(Pos(x, y), fill))
          .mkString(cellSep)
        .mkString(rowSep)

  override def toString: String = mkString()

  /** Equality is by cell map only. Custom [[bounds]] that still cover the same
    * cells do not affect equality (two sparse maps with identical content are equal
    * even if one was built with looser explicit bounds).
    */
  override def equals(other: Any): Boolean =
    other match
      case that: MapGrid[?] => cells == that.cells
      case _ => false

  override def hashCode(): Int = cells.hashCode()

object MapGrid:
  /** Sparse char grid; `.` is background and is dropped. */
  given parseCharMapGrid: Parse[MapGrid[Char]] =
    summon[Parse[Grid[Char]]].map(g => fromGrid(g, _ == '.'))

  def empty[A]: MapGrid[A] = new MapGrid(Map.empty, Box.Empty)

  def fromMap[A](cells: Map[Pos, A]): MapGrid[A] =
    if cells.isEmpty then empty
    else new MapGrid(cells, Box.bounding(cells.keys))

  def fromMap[A](cells: Map[Pos, A], bounds: Box): MapGrid[A] =
    if cells.isEmpty then empty
    else
      require(bounds.nonEmpty, "Non-empty MapGrid requires non-empty bounds")
      require(cells.keys.forall(bounds.contains), s"MapGrid bounds $bounds do not contain all cells")
      new MapGrid(cells, bounds)

  def single[A](pos: Pos, value: A): MapGrid[A] =
    fromMap(Map(pos -> value))

  def fromIterable[A](items: Iterable[(Pos, A)]): MapGrid[A] =
    fromMap(items.toMap)

  /** Creates a MapGrid from a dense Grid, excluding values that match the filter. */
  def fromGrid[A](grid: Grid[A], exclude: A => Boolean = (a: A) => false): MapGrid[A] =
    val cells = grid.iterator.collect { case (pos, value) if !exclude(value) => pos -> value }.toMap
    fromMap(cells)

  /** Parses a character grid into MapGrid[Char], excluding a specific background character. */
  def parseChars(input: String, background: Char = '.'): MapGrid[Char] =
    val cells = for
      (line, y) <- input.linesIterator.zipWithIndex
      (ch, x) <- line.zipWithIndex
      if ch != background
    yield Pos(x, y) -> ch
    fromMap(cells.toMap)

  /** Parses a character grid into MapGrid[Char] */
  def fromString(input: String): MapGrid[Char] =
    parseChars(input)
