package mckey_lib.grid

import mckey_lib.Neighbors
import mckey_lib.geometry.grid.*

import scala.collection.mutable

/** An immutable dense rectangular grid whose top-left position is `Pos.Zero`.
  *
  * Values are stored in row-major order. Empty grids are canonicalized to
  * dimensions `0 x 0`.
  */
final class Grid[+A] private (
    val width: Int,
    val height: Int,
    private val cells: Vector[A]
) derives CanEqual:

  require(
    cells.size == width * height,
    s"Expected ${width * height} cells for ${width}x$height grid, got ${cells.size}"
  )

  def dimensions: Pos = Pos(width, height)
  def area: Int = cells.size
  def bounds: Box =
    if isEmpty then Box.Empty
    else Box(Pos.Zero, Pos(width - 1, height - 1))

  def isEmpty: Boolean = cells.isEmpty
  def nonEmpty: Boolean = cells.nonEmpty

  /** True when `pos` lies inside the dense rectangle `[0,width) × [0,height)`. */
  def contains(pos: Pos): Boolean =
    pos.x >= 0 && pos.x < width && pos.y >= 0 && pos.y < height

  /** Alias for [[contains]] — emphasises geometric bounds, not “has a cell value”. */
  inline def inBounds(pos: Pos): Boolean = contains(pos)

  private inline def index(pos: Pos): Int = pos.y * width + pos.x
  private inline def posAt(i: Int): Pos = Pos(i % width, i / width)

  private def requirePosition(pos: Pos): Unit =
    if !contains(pos) then
      throw IndexOutOfBoundsException(s"Position $pos is outside grid bounds $bounds")

  def apply(pos: Pos): A =
    if !contains(pos) then
      throw IndexOutOfBoundsException(s"Position $pos is outside grid bounds $bounds")
    cells(index(pos))

  /** Fast unchecked access. Use only when `pos` is known to be inside this grid. */
  inline def applyUnsafe(pos: Pos): A =
    cells(index(pos))

  def get(pos: Pos): Option[A] =
    Option.when(contains(pos))(cells(index(pos)))

  def getOrElse[B >: A](pos: Pos, orElse: => B): B =
    if contains(pos) then cells(index(pos)) else orElse

  def updated[B >: A](pos: Pos, value: B): Grid[B] =
    requirePosition(pos)
    Grid.fromValues(width, height, cells.updated(index(pos), value))

  /** Updates `pos` if it is inside this grid; otherwise returns this grid unchanged. */
  def updatedIfContains[B >: A](pos: Pos, value: B): Grid[B] =
    if contains(pos) then updated(pos, value) else this

  /** Applies all updates. Duplicate positions use the last value. */
  def updatedAll[B >: A](entries: IterableOnce[(Pos, B)]): Grid[B] =
    val updates = mutable.HashMap.empty[Int, B]
    entries.iterator.foreach: (pos, value) =>
      requirePosition(pos)
      updates.update(index(pos), value)

    if updates.isEmpty then this
    else
      Grid.fromValues(
        width,
        height,
        cells.indices.iterator.map: i =>
          updates.getOrElse(i, cells(i))
      )

  def iterator: Iterator[(Pos, A)] =
    cells.iterator.zipWithIndex.map: (value, i) =>
      posAt(i) -> value

  def allPos: Iterator[Pos] =
    cells.indices.iterator.map(posAt)

  def values: Iterator[A] = cells.iterator

  def row(y: Int): Vector[A] =
    if y < 0 || y >= height then
      throw IndexOutOfBoundsException(s"Row $y is outside grid height $height")
    cells.slice(y * width, (y + 1) * width)

  def col(x: Int): Vector[A] =
    if x < 0 || x >= width then
      throw IndexOutOfBoundsException(s"Column $x is outside grid width $width")
    Vector.tabulate(height)(y => cells(y * width + x))

  def rows: Iterator[Vector[A]] =
    (0 until height).iterator.map(row)

  def cols: Iterator[Vector[A]] =
    (0 until width).iterator.map(col)

  def map[B](f: A => B): Grid[B] =
    Grid.fromValues(width, height, cells.map(f))

  def mapPos[B](f: (Pos, A) => B): Grid[B] =
    Grid.fromValues(
      width,
      height,
      cells.zipWithIndex.map: (value, i) =>
        f(posAt(i), value)
    )

  def count(predicate: A => Boolean): Int =
    cells.count(predicate)

  def countA[B >: A](value: B): Int = count(_ == value)

  def posWhere(predicate: A => Boolean): Option[Pos] =
    val i = cells.indexWhere(predicate)
    if i < 0 then None else Some(posAt(i))

  def posWhere(predicate: (Pos, A) => Boolean): Option[Pos] =
    iterator.collectFirst:
      case (pos, value) if predicate(pos, value) => pos

  def posOf[B >: A](value: B): Option[Pos] =
    posWhere(_ == value)

  def allPosOf[B >: A](value: B): Iterator[Pos] =
    allPosWhere(_ == value)

  def allPosWhere(predicate: A => Boolean): Iterator[Pos] =
    iterator.collect:
      case (pos, value) if predicate(value) => pos

  def allPosWhere(predicate: (Pos, A) => Boolean): Iterator[Pos] =
    iterator.collect:
      case (pos, value) if predicate(pos, value) => pos

  private def transformed[B](
      newWidth: Int,
      newHeight: Int
  )(source: (Int, Int) => B): Grid[B] =
    Grid.tabulate(newWidth, newHeight)(pos => source(pos.x, pos.y))

  def transpose: Grid[A] =
    transformed(height, width)((x, y) => apply(Pos(y, x)))

  def rotCW(turns: Int = 1): Grid[A] =
    Math.floorMod(turns, 4) match
      case 0 => this
      case 1 => transformed(height, width)((x, y) => apply(Pos(y, height - 1 - x)))
      case 2 => transformed(width, height)((x, y) => apply(Pos(width - 1 - x, height - 1 - y)))
      case 3 => transformed(height, width)((x, y) => apply(Pos(width - 1 - y, x)))

  def rotCCW(turns: Int = 1): Grid[A] =
    rotCW(-turns)

  def flipX: Grid[A] =
    transformed(width, height)((x, y) => apply(Pos(width - 1 - x, y)))

  def flipY: Grid[A] =
    transformed(width, height)((x, y) => apply(Pos(x, height - 1 - y)))

  /** Returns all 8 orientations: 4 rotations and their mirrored variants.
    *
    * Symmetric grids can produce duplicate orientations. Use `.distinct` when
    * uniqueness is required and materialisation is acceptable.
    */
  def orientations: Iterator[Grid[A]] =
    Iterator.iterate(this)(_.rotCW()).take(4) ++
      Iterator.iterate(flipX)(_.rotCW()).take(4)

  def near(
      directions: Seq[Dir]
  )(
      predicate: (Grid[A], Pos, Pos) => Boolean = (_, _, _) => true
  ): Neighbors[Pos] =
    pos =>
      directions
        .map(pos + _)
        .filter(contains)
        .filter(next => predicate(this, pos, next))

  /** Flood fill from `start` over cells accepted by `canVisit`. */
  def floodFill(
      start: Pos,
      canVisit: (Pos, A) => Boolean = (_, _) => true,
      directions: Seq[Dir] = Dirs.Axis
  ): Set[Pos] =
    if !contains(start) || !canVisit(start, apply(start)) then Set.empty
    else
      val neighbors: Neighbors[Pos] = near(directions): (_, _, next) =>
        canVisit(next, apply(next))
      mckey_lib.traverse.BFS.floodFill(start, neighbors)

  /** Connected components joined by adjacent cell pairs satisfying `same`. */
  def components(
      same: (A, A) => Boolean = _ == _,
      directions: Seq[Dir] = Dirs.Axis
  ): List[Set[Pos]] =
    val remaining = scala.collection.mutable.Set.from(allPos)
    val result = scala.collection.mutable.ListBuffer.empty[Set[Pos]]
    while remaining.nonEmpty do
      val start = remaining.head
      val component = scala.collection.mutable.Set(start)
      val toVisit = scala.collection.mutable.Queue(start)
      remaining -= start
      while toVisit.nonEmpty do
        val current = toVisit.dequeue()
        val adjacent = near(directions): (_, _, candidate) =>
          remaining.contains(candidate) && same(apply(current), apply(candidate))
        for next <- adjacent(current) do
          remaining -= next
          component += next
          toVisit.enqueue(next)
      remaining --= component
      result += component.toSet
    result.toList

  def mkString(
      cellSep: String = "",
      rowSep: String = "\n"
  ): String =
    render(_.toString, cellSep, rowSep)

  def render(
      show: A => String,
      cellSep: String = "",
      rowSep: String = "\n"
  ): String =
    (0 until height).iterator
      .map: y =>
        val offset = y * width
        (0 until width).iterator
          .map(x => show(cells(offset + x)))
          .mkString(cellSep)
      .mkString(rowSep)

  def renderPos(
      show: (Pos, A) => String,
      cellSep: String = "",
      rowSep: String = "\n"
  ): String =
    (0 until height).iterator
      .map: y =>
        (0 until width).iterator
          .map: x =>
            val pos = Pos(x, y)
            show(pos, cells(index(pos)))
          .mkString(cellSep)
      .mkString(rowSep)

  override def toString: String = mkString()

  override def equals(other: Any): Boolean =
    other match
      case that: Grid[?] =>
        width == that.width &&
          height == that.height &&
          cells == that.cells
      case _ => false

  override def hashCode(): Int = (width, height, cells).##

object Grid:

  private def checkedArea(width: Int, height: Int): Int =
    require(width >= 0 && height >= 0, s"Grid dimensions must be non-negative: ${width}x$height")
    require((width == 0) == (height == 0), s"An empty grid must have dimensions 0x0: ${width}x$height")
    val area = width.toLong * height.toLong
    require(area <= Int.MaxValue, s"Grid is too large: ${width}x$height")
    area.toInt

  def empty[A]: Grid[A] =
    new Grid(0, 0, Vector.empty)

  def apply[A](rows: Seq[Seq[A]]): Grid[A] =
    fromRows(rows)

  /** Creates a grid from rectangular rows. Zero-width rows become `Grid.empty`. */
  def fromRows[A](rows: Seq[Seq[A]]): Grid[A] =
    val data = rows.iterator.map(_.toVector).toVector
    if data.isEmpty then empty
    else
      val width = data.head.size
      require(
        data.forall(_.size == width),
        s"Grid rows must have equal widths: ${data.map(_.size).mkString(", ")}"
      )
      if width == 0 then empty
      else new Grid(width, data.size, data.flatten)

  def fromValues[A](
      width: Int,
      height: Int,
      values: IterableOnce[A]
  ): Grid[A] =
    val area = checkedArea(width, height)
    val cells = values.iterator.toVector
    if area == 0 then
      require(cells.isEmpty, s"Expected no cells for an empty grid, got ${cells.size}")
      empty
    else
      new Grid(width, height, cells)

  def fill[A](width: Int, height: Int)(value: => A): Grid[A] =
    val area = checkedArea(width, height)
    if area == 0 then empty
    else fromValues(width, height, Vector.fill(area)(value))

  def fill[A](dimensions: Pos)(value: => A): Grid[A] =
    fill(dimensions.x, dimensions.y)(value)

  def tabulate[A](width: Int, height: Int)(f: Pos => A): Grid[A] =
    val area = checkedArea(width, height)
    if area == 0 then empty
    else
      fromValues(
        width,
        height,
        Vector.tabulate(area): i =>
          f(Pos(i % width, i / width))
      )

  def tabulate[A](dimensions: Pos)(f: Pos => A): Grid[A] =
    tabulate(dimensions.x, dimensions.y)(f)
