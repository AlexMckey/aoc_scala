package e2024.q02

import mckey_lib.ebc.*
import mckey_lib.grids.*
import mckey_lib.syntax.*

object Part3 extends Part[Inscription]:
  override val tests = List(
    PartTest("Wrap", "WORDS:AA\n\nAABA", Some(3)),
    PartTest("Down", "WORDS:AC\n\nAB\nCB", Some(2)),
    PartTest("Grid", "WORDS:AB,BC\n\nABCA\nBCAB", Some(8))
  )

  /** East wraps across the left and right edges. South stops at the bottom. */
  override def solve(inscription: Inscription): EResult =
    val grid = CharGrid.fromString(inscription.text)
    val hit = Array.ofDim[Boolean](grid.height, grid.width)
    var total = 0
    val longest = inscription.words.map(_.length).maxOption.getOrElse(0)
    val path = new Array[Pos](longest)

    def mark(pos: Pos): Unit =
      if !hit(pos.y)(pos.x) then
        hit(pos.y)(pos.x) = true
        total += 1

    def step(pos: Pos, dir: Dir, wrapX: Boolean): Option[Pos] =
      val next = pos.toDir(dir)
      val moved = if wrapX then Pos(next.x %% grid.width, next.y) else next
      Option.when(grid.contains(moved))(moved)

    def trace(start: Pos, dir: Dir, wrapX: Boolean, word: String): Unit =
      var pos = start
      var i = 0
      var found = true
      while found && i < word.length do
        if grid(pos) != word(i) then found = false
        else
          path(i) = pos
          i += 1
          if i < word.length then
            step(pos, dir, wrapX) match
              case Some(next) => pos = next
              case None       => found = false
      if found then
        var k = 0
        while k < word.length do
          mark(path(k))
          k += 1

    for
      word <- Inscription.withReverses(inscription.words)
      start <- grid.allPos
    do
      trace(start, Dir.E, wrapX = true, word)
      trace(start, Dir.S, wrapX = false, word)

    total.toRight

@main def run3(): Unit = Quest02.runPart(3)
