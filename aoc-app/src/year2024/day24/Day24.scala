package year2024.day24

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.ops.EitherOps.toRight
import mckey_lib.parser.{Parser, ParserError}
import year2024.Year2024Day

type Wire = String
type Input = Circuit

enum GateType:
  case AND, OR, XOR

  def apply(left: Int, right: Int): Int = this match
    case AND => left & right
    case OR  => left | right
    case XOR => left ^ right

  def expression(left: String, right: String): String =
    Vector(left, right).sorted.mkString("(", s" $this ", ")")

case class Gate(kind: GateType, left: Wire, right: Wire)

case class Circuit(inputs: Map[Wire, Int], gates: Map[Wire, Gate]):
  def output(prefix: String): Long =
    keys(prefix).foldRight(0L): (wire, value) =>
      (value << 1) + evaluate(wire, Set.empty)

  def broken: Boolean = output("x") + output("y") != output("z")

  def swappedOutputs: Either[AOCError, String] =
    Iterator.unfold(this): circuit =>
      Option.when(circuit.broken)(circuit.nextFix).flatten
    .flatten
    .toVector
    .sorted
    .mkString(",")
    .toRight

  private def swap(first: Wire, second: Wire): Circuit =
    copy(gates = gates.updated(first, gates(second)).updated(second, gates(first)))

  private def keys(prefix: String): Vector[Wire] =
    (inputs.keySet ++ gates.keySet).iterator.filter(_.startsWith(prefix)).toVector.sorted

  private def evaluate(wire: Wire, seen: Set[Wire]): Int =
    if seen(wire) then -1
    else gates.get(wire) match
      case Some(Gate(kind, left, right)) => kind(evaluate(left, seen + wire), evaluate(right, seen + wire))
      case None                         => inputs.getOrElse(wire, -1)

  private def expression(wire: Wire, seen: Set[Wire] = Set.empty): String =
    if seen(wire) then ""
    else gates.get(wire) match
      case Some(Gate(kind, left, right)) => kind.expression(expression(left, seen + wire), expression(right, seen + wire))
      case None                          => wire

  private def upstream(wire: Wire): Set[Wire] = gates.get(wire) match
    case Some(Gate(_, left, right)) => Set(wire) ++ upstream(left) ++ upstream(right)
    case None                       => Set.empty

  private def wire(prefix: String, bit: Int): String = f"$prefix$bit%02d"

  private def carry(bit: Int): String =
    val (x, y) = wire("x", bit) -> wire("y", bit)
    if bit == 0 then GateType.AND.expression(x, y)
    else
      GateType.OR.expression(
        GateType.AND.expression(GateType.XOR.expression(x, y), carry(bit - 1)),
        GateType.AND.expression(x, y)
      )

  private def expectedSum(bit: Int): String =
    val (x, y) = wire("x", bit) -> wire("y", bit)
    if bit == 0 then GateType.XOR.expression(x, y)
    else GateType.XOR.expression(GateType.XOR.expression(x, y), carry(bit - 1))

  private def nextFix: Option[(Vector[Wire], Circuit)] =
    (for
      outputWire <- keys("z").iterator
      bit <- outputWire.stripPrefix("z").toIntOption.iterator
      if expression(outputWire) != expectedSum(bit)
      first <- upstream(outputWire).iterator
      second <- gates.keysIterator
      fixed = swap(first, second)
      if fixed.expression(outputWire) == expectedSum(bit)
    yield Vector(first, second) -> fixed).nextOption()

given Parser[Input] = input =>
  Parser.blocks[String].parse(input).flatMap:
    case initial :: gateLines :: Nil =>
      val inputs = Parser.traverse(initial.linesIterator): line =>
        line.split(": ", 2).toList match
          case wire :: value :: Nil => value.toIntOption.map(wire -> _).toRight(ParserError(s"Invalid wire value: $line"))
          case _                    => Left(ParserError(s"Invalid wire value: $line"))
      val gates = Parser.traverse(gateLines.linesIterator): line =>
        line.split(" ").toList match
          case left :: operation :: right :: "->" :: output :: Nil =>
            GateType.values.find(_.toString == operation)
              .map(kind => output -> Gate(kind, left, right))
              .toRight(ParserError(s"Invalid gate: $line"))
          case _ => Left(ParserError(s"Invalid gate: $line"))
      for initialValues <- inputs; gateValues <- gates yield Circuit(initialValues.toMap, gateValues.toMap)
    case _ => Left(ParserError("Expected initial wires and gates"))

object Day24 extends Year2024Day[Input](24, "Crossed Wires"):
  private val smallSample =
    """x00: 1
      |x01: 1
      |x02: 1
      |y00: 0
      |y01: 1
      |y02: 0
      |
      |x00 AND y00 -> z00
      |x01 XOR y01 -> z01
      |x02 OR y02 -> z02""".stripMargin

  private val largeSample =
    """x00: 1
      |x01: 0
      |x02: 1
      |x03: 1
      |x04: 0
      |y00: 1
      |y01: 1
      |y02: 1
      |y03: 1
      |y04: 1
      |
      |ntg XOR fgs -> mjb
      |y02 OR x01 -> tnw
      |kwq OR kpj -> z05
      |x00 OR x03 -> fst
      |tgd XOR rvg -> z01
      |vdt OR tnw -> bfw
      |bfw AND frj -> z10
      |ffh OR nrd -> bqk
      |y00 AND y03 -> djm
      |y03 OR y00 -> psh
      |bqk OR frj -> z08
      |tnw OR fst -> frj
      |gnj AND tgd -> z11
      |bfw XOR mjb -> z00
      |x03 OR x00 -> vdt
      |gnj AND wpb -> z02
      |x04 AND y00 -> kjc
      |djm OR pbm -> qhw
      |nrd AND vdt -> hwm
      |kjc AND fst -> rvg
      |y04 OR y02 -> fgs
      |y01 AND x02 -> pbm
      |ntg OR kjc -> kwq
      |psh XOR fgs -> tgd
      |qhw XOR tgd -> z09
      |pbm OR djm -> kpj
      |x03 XOR y03 -> ffh
      |x00 XOR y04 -> ntg
      |bfw OR bqk -> z06
      |nrd XOR fgs -> wpb
      |frj XOR qhw -> z04
      |bqk OR frj -> z07
      |y03 OR x01 -> nrd
      |hwm AND bqk -> z03
      |tgd XOR rvg -> z12
      |tnw OR pbm -> gnj""".stripMargin

  override def part1(circuit: Input): EResult = circuit.output("z").toRight

  override def part2(circuit: Input): EResult = circuit.swappedOutputs

  override val tests: List[TestCase] = List(
    TestCase("Official small sample", smallSample, Some(4) -> None),
    TestCase("Official large sample", largeSample, Some(2024) -> None)
  )

  override val expected: ExpectedResult = Some(38869984335432L) -> Some("drg,gvw,jbp,jgc,qjb,z15,z22,z35")

@main def run(): Unit = Day24.runStandalone

// Year 2024 Day 24: Crossed Wires
//   === TEST: Official small sample ===
// [V] Part 1: 4
//   === TEST: Official large sample ===
// [V] Part 1: 2024
//
// === Running on Real Data ===
// Parse : [ 5.64ms | 1.00MB ]
// [V] Part 1: [ 11.8ms | 3.17MB ] -> 38869984335432
// [V] Part 2: [ 4.37s | 177.07MB ] -> drg,gvw,jbp,jgc,qjb,z15,z22,z35
