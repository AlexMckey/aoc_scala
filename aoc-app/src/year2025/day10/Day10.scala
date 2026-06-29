package year2025.day10

import com.microsoft.z3.{ArithExpr, Context, IntSort, Status}
import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.Parser
import mckey_lib.traverse.BFS
import year2025.Year2025Day

import scala.jdk.CollectionConverters.*

type Group = List[Int]

extension (group: Group)
  def asMask: Int = group.foldLeft(0)((mask, i) => mask ^ (1 << i))

case class Lights(mask: Int, size: Int):
  override def toString: String =
    (0 until size).map(i => if ((mask & (1 << i)) != 0) '#' else '.').mkString

  def pushed(button: Group): Lights = copy(mask = mask ^ button.asMask)

object Lights:
  def apply(s: String): Lights =
    Lights(s.indices.filter(s(_) == '#').foldLeft(0)((mask, i) => mask | (1 << i)), s.length)

case class Machine(lights: Lights, buttons: List[Group], joltage: Group):
  def lightPressCount: Option[Int] =
    BFS[Lights](Lights(0, lights.size), current => buttons.map(current.pushed)).search(lights).map(_._2)

  def joltagePressCount: Either[AOCError, Int] =
    val ctx = new Context(Map("model" -> "true").asJava)
    try
      import ctx.*
      val optimizer = mkOptimize()

      val buttonPresses = buttons.indices.map(i => mkIntConst(s"x$i")).toList
      buttonPresses.foreach(presses => optimizer.Add(mkGe(presses, mkInt(0))))

      def sum(expressions: Iterable[ArithExpr[IntSort]]): ArithExpr[IntSort] =
        expressions.foldLeft[ArithExpr[IntSort]](mkInt(0))(mkAdd(_, _))

      val totalPresses = sum(buttonPresses)
      optimizer.MkMinimize(totalPresses)

      joltage.indices.foreach: light =>
        val pressesForLight =
          buttons.zip(buttonPresses).collect:
            case (button, presses) if button.contains(light) => presses

        optimizer.Add(mkEq(sum(pressesForLight), mkInt(joltage(light))))

      optimizer.Check() match
        case Status.SATISFIABLE =>
          optimizer.getModel.evaluate(totalPresses, false).toString.toIntOption
            .toRight(AOCError.RuntimeError("Z3 returned a non-integer objective value"))
        case other =>
          Left(AOCError.RuntimeError(s"Z3 could not solve the joltage system: $other"))
    finally ctx.close()

type Input = List[Machine]

private val machineRegex = raw"\[([.#]+)] (.+) \{((?:\d+,?)+)}".r

private case class MachineFields(lights: String, buttons: List[Group], joltage: Group):
  def toMachine: Machine = Machine(Lights(lights), buttons, joltage)

given Parser[Group] = Parser.ints
given Parser[List[Group]] = Parser.splitSeq(" ")
given Parser[Machine] = Parser.matchedAs[MachineFields](machineRegex).map(_.toMachine)
given Parser[Input] = Parser.nonEmptyLines[Machine]

object Day10 extends Year2025Day[Input](10, "Balance Bots"):
  override def part1(data: Input): EResult =
    data.map(machine => machine.lightPressCount.getOrElse(0)).sum.toRight

  override def part2(data: Input): EResult =
    data.foldLeft(Right(0): Either[AOCError, Int]):
      (total, machine) =>
        for
          acc   <- total
          count <- machine.joltagePressCount
        yield acc + count

  override val tests: List[TestCase] = List(
    TestCase(
      "Official sample",
      """[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}
        |[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}
        |[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}""".stripMargin,
      Some(7) -> Some(33)
    )
  )

  override val expected: ExpectedResult = Some(428) -> Some(16613)

@main def run(): Unit = Day10.runStandalone

//Year 2025 Day 10: Balance Bots
//   === TEST: Official sample ===
// [V] Part 1: 7
// [V] Part 2: 33
//
//=== Running on Real Data ===
//Year 2025 Day 10: Balance Bots
//     Parse : [ 47.0ms |    3,95MB ]
// [V] Part 1: [ 52.3ms |    5,19MB ] -> 428
// [V] Part 2: [  1.24s |    2,44MB ] -> 16613
