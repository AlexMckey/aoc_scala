import scala.annotation.targetName

package object mckey_lib:
  // Root: Types
  export mckey_lib.number.{Extrema, given}
  // aoc_sol
  export mckey_lib.aoc_sol.AoCSol
  export mckey_lib.aoc_sol.AOCError
  export mckey_lib.aoc_sol.Config
  export mckey_lib.aoc_sol.SolId
  export mckey_lib.aoc_sol.TestCase
  export mckey_lib.aoc_sol.YearRunner
  // geometry
  export mckey_lib.geometry.Intersection
  export mckey_lib.geometry.grid.Box
  // graph
  export mckey_lib.graph.Graph
  export mckey_lib.graph.LabeledGraph
  // ops / collection / grid / search
  export mckey_lib.search.BinarySearch
  export mckey_lib.ops.BooleanOps
  export mckey_lib.search.CycleOps
  export mckey_lib.ops.DoubleOps
  export mckey_lib.ops.EitherOps
  export mckey_lib.grid.Grid
  export mckey_lib.grid.CharGrid
  export mckey_lib.grid.MapGrid
  export mckey_lib.ops.IntOps
  export mckey_lib.ops.IntegralOps
  export mckey_lib.collection.IterableOps
  export mckey_lib.collection.IteratorOps
  export mckey_lib.ops.LongOps
  export mckey_lib.ops.LoopOps
  export mckey_lib.collection.MapOps
  export mckey_lib.ops.OptionOps
  export mckey_lib.ops.StringOps
  export mckey_lib.ops.TupleOps
  export mckey_lib.collection.VectorOps
  // intervals
  export mckey_lib.intervals.Interval
  export mckey_lib.intervals.Interval.given
  export mckey_lib.intervals.IntervalSet
  export mckey_lib.geometry.math.Point
  export mckey_lib.geometry.math.toPoint
  // memo
  export mckey_lib.memo.Cache
  export mckey_lib.memo.Memo
  // modulus
  export mckey_lib.modulus.BigMod
  // parser
  export mckey_lib.parser.Parser
  export mckey_lib.parser.Parser.given
  export mckey_lib.parser.ParserError
  export mckey_lib.geometry.grid.Dir
  export mckey_lib.geometry.grid.Dir.given
  export mckey_lib.geometry.grid.Dir3D
  export mckey_lib.geometry.grid.Dir3D.given
  export mckey_lib.geometry.grid.Dirs
  export mckey_lib.geometry.grid.Dirs3D
  export mckey_lib.geometry.grid.Pos
  export mckey_lib.geometry.grid.Pos.given
  export mckey_lib.geometry.grid.Pos3D
  export mckey_lib.geometry.grid.Pos3D.given
  // queue
  export mckey_lib.queue.Priority
  export mckey_lib.queue.Queue
  // rational
  export mckey_lib.rational.Rational
  // traverse
  export mckey_lib.traverse.AStar
  export mckey_lib.traverse.BFS
  export mckey_lib.traverse.DFS
  export mckey_lib.traverse.Dijkstra
  export mckey_lib.traverse.PathSearch
  export mckey_lib.traverse.Search
  export mckey_lib.traverse.TSort
  // typeclasses
  export mckey_lib.typeclasses.Monoid
  export mckey_lib.typeclasses.Multiplication
  export mckey_lib.typeclasses.Semigroup
  // Original extensions
  extension [A](a: A)
    inline def pipe[B](inline f: A => B): B = f(a)
    @targetName("pipe")
    inline def |>[B](inline f: A => B): B = f(a)
