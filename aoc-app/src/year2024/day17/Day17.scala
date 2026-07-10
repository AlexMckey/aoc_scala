package year2024.day17

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.parser.Parser
import year2024.Year2024Day

final case class Registers(a: Long, b: Long, c: Long)
final case class Computer(registers: Registers, program: Vector[Int])

type Input = Computer

given Parser[Input] = Parser.longs.map: values =>
  Computer(Registers(values(0), values(1), values(2)), values.drop(3).map(_.toInt).toVector)

object Day17 extends Year2024Day[Input](17, "Chronospatial Computer"):
  private def execute(computer: Input)(onOutput: Int => Boolean): Boolean =
    var a = computer.registers.a
    var b = computer.registers.b
    var c = computer.registers.c
    var ip = 0
    var completed = true

    def combo(operand: Int): Long = operand match
      case 0 | 1 | 2 | 3 => operand
      case 4             => a
      case 5             => b
      case 6             => c
      case 7             => throw IllegalArgumentException("Reserved combo operand: 7")

    while ip < computer.program.length && completed do
      val opcode = computer.program(ip)
      val operand = computer.program(ip + 1)

      opcode match
        case 0 => a >>= combo(operand).toInt; ip += 2
        case 1 => b ^= operand; ip += 2
        case 2 => b = combo(operand) & 7; ip += 2
        case 3 => ip = if a == 0 then ip + 2 else operand
        case 4 => b ^= c; ip += 2
        case 5 =>
          completed = onOutput((combo(operand) & 7).toInt)
          ip += 2
        case 6 => b = a >> combo(operand).toInt; ip += 2
        case 7 => c = a >> combo(operand).toInt; ip += 2

    completed

  private def output(computer: Input): String =
    val values = Vector.newBuilder[Int]
    execute(computer): value =>
      values += value
      true
    values.result().mkString(",")

  private def outputsExactly(program: Vector[Int], a: Long, expected: Vector[Int]): Boolean =
    var index = 0
    val completed = execute(Computer(Registers(a, 0, 0), program)): value =>
      val matches = index < expected.length && value == expected(index)
      if matches then index += 1
      matches
    completed && index == expected.length

  private def findQuine(program: Vector[Int]): Option[Long] =
    def search(index: Int, prefix: Long): Option[Long] =
      (0L until 8).iterator
        .map: digit =>
          val candidate = prefix * 8 + digit
          if outputsExactly(program, candidate, program.drop(index)) then
            if index == 0 then Some(candidate) else search(index - 1, candidate)
          else None
        .collectFirst { case Some(candidate) => candidate }

    search(program.length - 1, 0L)

  override def part1(computer: Input): EResult = Right(output(computer))

  override def part2(computer: Input): EResult =
    findQuine(computer.program).toRight(AOCError.Unsolved("No quine register A found"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Official output sample",
      """Register A: 729
        |Register B: 0
        |Register C: 0
        |
        |Program: 0,1,5,4,3,0""".stripMargin,
      Some("4,6,3,5,6,3,5,2,1,0") -> None
    ),
    TestCase(
      "Official quine sample",
      """Register A: 2024
        |Register B: 0
        |Register C: 0
        |
        |Program: 0,3,5,4,3,0""".stripMargin,
      Some("5,7,3,0") -> Some(117440L)
    )
  )

  override val expected: ExpectedResult =
    Some("1,5,3,0,2,5,2,5,3") -> Some(108107566389757L)

@main def run(): Unit = Day17.runStandalone

//Year 2024 Day 17: Chronospatial Computer
//   === TEST: Official output sample ===
// [V] Part 1: 4,6,3,5,6,3,5,2,1,0
//   === TEST: Official quine sample ===
// [V] Part 1: 5,7,3,0
// [V] Part 2: 117440
//
//=== Running on Real Data ===
//Year 2024 Day 17: Chronospatial Computer
//     Parse : [ 0.92ms | 373.25KB ]
// [V] Part 1: [ 0.79ms | 223.95KB ] -> 1,5,3,0,2,5,2,5,3
// [V] Part 2: [ 5.39ms | 149.37KB ] -> 108107566389757
