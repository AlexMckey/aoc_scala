package mckey_lib.grid.walker

import mckey_lib.geometry.grid.{Dir, Pos}

/** Grid walker state: current position plus facing direction. */
final case class Walker(pos: Pos, dir: Dir):

  /** Moves one step forward in the current direction. */
  def step: Walker = forward()

  /** Moves one step backward, keeping the current facing direction. */
  def stepBack: Walker = backward()

  /** Moves in an arbitrary direction by `count` cells. */
  def move(dir: Dir, count: Int = 1): Walker =
    Walker.validateMove(dir, count)
    if count == 0 then this else copy(pos = pos.toDir(dir, count))

  /** Moves by a parsed instruction pair `(direction, count)`. */
  def move(dc: (Dir, Int)): Walker = move(dc._1, dc._2)

  /** Moves several steps forward in the current direction. */
  def forward(count: Int = 1): Walker = move(dir, count)

  /** Moves several steps backward, keeping the current facing direction. */
  def backward(count: Int = 1): Walker = move(dir.flip, count)

  /** Turns right in place. */
  def turnRight: Walker = copy(dir = dir.rotR)

  /** Turns left in place. */
  def turnLeft: Walker = copy(dir = dir.rotL)

  /** Turns around in place. */
  def turnAround: Walker = copy(dir = dir.flip)

  /** Next `count` states, excluding the current state. */
  def walk(count: Int, next: Walker => Walker = _.step): Iterator[Walker] =
    require(count >= 0, s"Walk step count must be non-negative, got $count")
    if count == 0 then Iterator.empty else Iterator.iterate(next(this))(next).take(count)

  /** Walks while `f` is true for the next state, excluding the current state. */
  def walkWhile(f: Walker => Boolean, next: Walker => Walker = _.step): Iterator[Walker] =
    Iterator.iterate(next(this))(next).takeWhile(f)

  /** Walks while `f` is true and returns the accepted path plus the first rejected state.
    *
    * This method terminates only if `f` eventually becomes false.
    */
  def walkUntil(
      f: Walker => Boolean,
      next: Walker => Walker = _.step
  ): (Vector[Walker], Walker) =
    val path = Vector.newBuilder[Walker]
    var current = next(this)
    while f(current) do
      path += current
      current = next(current)
    (path.result(), current)

object Walker:
  /** Creates a walker at the given position and direction. */
  def at(pos: Pos, dir: Dir = Dir.N): Walker = Walker(pos, dir)

  private def validateMove(dir: Dir, count: Int): Unit =
    require(count >= 0, s"Walk step count must be non-negative, got $count")
    require(count == 0 || !dir.isStand, "Cannot move in Stand direction")
