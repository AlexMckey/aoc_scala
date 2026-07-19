import mckey_lib.grids.{Grid, MapGrid}
import mckey_lib.geometry.grid.*
import mckey_lib.traverse.BFS

val gridExamples = {
  println("=== Dense grids ===")

  val maze: Grid[Char] = Grid(Vector(
    "S..#.",
    ".#.#.",
    ".#..E",
    "....."
  ).map(_.toVector))

  println(s"Dimensions: ${maze.dimensions}, area: ${maze.area}")
  println(s"Start: ${maze.posOf('S')}, end: ${maze.posOf('E')}")
  println(s"Walls: ${maze.allPosOf('#').toSet}")
  println(s"Safe lookup outside the grid: ${maze.get(Pos(-1, 0))}")
  println(s"Updated grid:\n${maze.updated(Pos(1, 0), 'x').mkString()}")
  println(s"Clockwise rotation:\n${maze.rotCW().mkString()}")
  println(s"Horizontal flip:\n${maze.flipX.mkString()}")

  val highlighted = maze.renderPos: (pos, char) =>
    if pos == Pos(0, 0) then "@" else char.toString
  println(s"Custom rendering:\n$highlighted")

  println("\n=== Grid neighbors connected to BFS ===")

  val start = maze.posOf('S').get
  val end = maze.posOf('E').get
  val neighbors = maze.near(Dirs.Axis): (grid, _, next) =>
    grid(next) != '#'
  val bfs = BFS(start, neighbors)
  val path = bfs.findPath(end)
  val pathCells = path.toSet -- Set(start, end)
  val renderedPath = maze.renderPos: (pos, char) =>
    if pathCells.contains(pos) then "*" else char.toString

  println(s"Shortest path length: ${bfs.distanceTo(end)}")
  println(s"Shortest path: $path")
  println(s"Rendered path:\n$renderedPath")

  println("\n=== Sparse grids and coordinate preservation ===")

  {
    val sparse = MapGrid.fromMap(Map(
      Pos(-2, 4) -> 'A',
      Pos(0, 4) -> 'B',
      Pos(-1, 5) -> 'C'
    ))

    println(s"Sparse bounding box: ${sparse.bounds}")
    println(s"Sparse rendering:\n${sparse.renderWithDefault(' ')(_.toString)}")
    println(s"Dense conversion with fill:\n${sparse.toGrid('-').mkString("\n")}")
    println(s"Clockwise sparse rotation:\n${sparse.rotCW.renderWithDefault(' ')(_.toString)}")
  }

  println("\n=== Positions converted to a dense grid ===")

  val shape = Set(Pos(0, 0), Pos(1, 0), Pos(1, 1), Pos(2, 1))
  val shapeGrid = MapGrid.fromMap(shape.map(_ -> '#').toMap).toGrid('.')
  println(shapeGrid.mkString())
}
