import mckey_lib.geometry.grid.Pos3D
import mckey_lib.parser.Parser

val sample =
  """162,817,812
    |57,618,57
    |906,360,560
    |592,479,940
    |352,342,300
    |466,668,158
    |542,29,236
    |431,825,988
    |739,650,466
    |52,470,668
    |216,146,977
    |819,987,18
    |117,168,530
    |805,96,715
    |346,949,466
    |970,615,88
    |941,993,340
    |862,61,35
    |984,92,344
    |425,690,689""".stripMargin

val points = Parser.nonEmptyLines[Pos3D].parse(sample).toOption.get

val edges =
  points
    .combinations(2)
    .map:
      case List(a, b) => (a, b, a <-> b)
      case other      => throw new IllegalStateException(s"Expected a pair, got ${other.size} points")
    .toVector
    .sortBy(_._3)

val firstTwentyEdges = edges.take(points.length)
val nearestDistances = firstTwentyEdges.map(_._3)

assert(points.size == 20)
assert(firstTwentyEdges.size == 20)
assert(nearestDistances.head == 51766L)
