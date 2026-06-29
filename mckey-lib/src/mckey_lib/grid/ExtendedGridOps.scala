package mckey_lib.grid

import mckey_lib.geometry.grid.{Dir, Pos}

import scala.util.matching.Regex

extension [A](grid: Grid[A])

  /** Extracts a rectangle and rebases its top-left position to `Pos.Zero`. */
  def slice(from: Pos, size: Pos): Grid[A] =
    require(size.x > 0 && size.y > 0, s"Slice size must be positive, got $size")
    val last = from + size - Pos(1, 1)
    require(
      grid.contains(from) && grid.contains(last),
      s"Slice from $from with size $size is outside grid bounds ${grid.bounds}"
    )
    Grid.tabulate(size)(pos => grid(from + pos))

  /** Returns all overlapping windows in row-major order. */
  def windows(size: Pos): Iterator[(Pos, Grid[A])] =
    require(size.x > 0 && size.y > 0, s"Window size must be positive, got $size")
    val maxX = grid.width - size.x
    val maxY = grid.height - size.y
    if maxX < 0 || maxY < 0 then Iterator.empty
    else
      for
        y <- (0 to maxY).iterator
        x <- (0 to maxX).iterator
        topLeft = Pos(x, y)
      yield topLeft -> grid.slice(topLeft, size)

  def windows(size: Int): Iterator[(Pos, Grid[A])] =
    windows(Pos(size, size))

  /** Splits the grid into non-overlapping, equally-sized blocks. */
  def blocks(size: Pos): Grid[Grid[A]] =
    require(size.x > 0 && size.y > 0, s"Block size must be positive, got $size")
    require(
      grid.width % size.x == 0 && grid.height % size.y == 0,
      s"Grid dimensions ${grid.dimensions} must be divisible by block size $size"
    )
    if grid.isEmpty then Grid.empty
    else
      Grid.tabulate(grid.width / size.x, grid.height / size.y): block =>
        grid.slice(Pos(block.x * size.x, block.y * size.y), size)

  def blocks(size: Int): Grid[Grid[A]] =
    blocks(Pos(size, size))

  /** Adds a border of `amount` cells on every side. */
  def pad(value: A, amount: Int = 1): Grid[A] =
    require(amount >= 0, s"Padding amount must be non-negative, got $amount")
    if amount == 0 then grid
    else if grid.isEmpty then Grid.empty
    else
      Grid.tabulate(grid.width + 2 * amount, grid.height + 2 * amount): pos =>
        grid.getOrElse(pos - Pos(amount, amount), value)

  /** Joins grids horizontally; this grid is placed on the left. */
  def stackH(other: Grid[A]): Grid[A] =
    if grid.isEmpty then other
    else if other.isEmpty then grid
    else
      require(
        grid.height == other.height,
        s"Grid heights must match: ${grid.height} != ${other.height}"
      )
      Grid.tabulate(grid.width + other.width, grid.height): pos =>
        if pos.x < grid.width then grid(pos)
        else other(Pos(pos.x - grid.width, pos.y))

  /** Joins grids vertically; this grid is placed above `other`. */
  def stackV(other: Grid[A]): Grid[A] =
    if grid.isEmpty then other
    else if other.isEmpty then grid
    else
      require(
        grid.width == other.width,
        s"Grid widths must match: ${grid.width} != ${other.width}"
      )
      Grid.tabulate(grid.width, grid.height + other.height): pos =>
        if pos.y < grid.height then grid(pos)
        else other(Pos(pos.x, pos.y - grid.height))

  /** Compares equally-sized grids cell by cell. */
  def corresponds[B](
      other: Grid[B]
  )(
      predicate: (A, B) => Boolean
  ): Boolean =
    grid.dimensions == other.dimensions &&
      grid.values.zip(other.values).forall(predicate.tupled)

extension [A](grid: Grid[Grid[A]])

  /** Joins an equally-sized rectangular grid of non-empty blocks. */
  def flatten: Grid[A] =
    if grid.isEmpty then Grid.empty
    else
      val first = grid(Pos.Zero)
      require(first.nonEmpty, "Cannot flatten empty inner grids")
      require(
        grid.values.forall(_.dimensions == first.dimensions),
        "All inner grids must have equal dimensions"
      )
      Grid.tabulate(grid.width * first.width, grid.height * first.height): pos =>
        val block = Pos(pos.x / first.width, pos.y / first.height)
        val inner = Pos(pos.x % first.width, pos.y % first.height)
        grid(block)(inner)

extension (grid: CharGrid)

  /** Finds starts of fixed-length character sequences matching `regex`.
    *
    * The search walks each ray explicitly with `Pos.goDir`. If the ray leaves
    * the grid before `length` cells are collected, that start/direction cannot
    * match.
    */
  def findPattern(
      length: Int,
      regex: Regex,
      directions: Seq[Dir] = Seq(Dir.E)
  ): Iterator[Pos] =
    require(length > 0, s"Pattern length must be positive, got $length")
    require(
      directions.forall(!_.isStand),
      s"Pattern directions must not contain zero-vector (Dir.Stand). Got: ${directions.filter(_.isStand)}"
    )

    for
      start <- grid.allPos
      direction <- directions.iterator
      chars = start
        .goDir(direction)
        .take(length)
        .map(grid.get)
        .takeWhile(_.isDefined)
        .flatten
        .toVector
      if chars.size == length && regex.matches(chars.mkString)
    yield start
