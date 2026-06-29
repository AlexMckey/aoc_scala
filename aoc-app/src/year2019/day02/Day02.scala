package year2019.day02

import mckey_lib.aoc_sol.{AOCError, EResult, ExpectedResult, TestCase}
import mckey_lib.parser.Parser
import year2019.Year2019Day

type Input = Array[Int]

//given Parser[Input] = Parser.splitSeq[Int](",").map(_.toArray)
given Parser[Input] = Parser.ints.map(_.toArray)

object Day02 extends Year2019Day[Input](2, "1202 Program Alarm"):

  private val Goal = 19690720

  private def patched(program: Input, noun: Int, verb: Int): Either[AOCError, Input] =
    if program.length < 3 then Left(AOCError.RuntimeError("Program is too short to patch noun and verb"))
    else
      val memory = program.clone
      memory(1) = noun
      memory(2) = verb
      Right(memory)

  private def run(program: Input): Either[AOCError, Input] =
    val memory = program.clone
    var pc = 0
    var halted = false
    var failure = Option.empty[AOCError]

    def fail[A](message: String): Option[A] =
      failure = Some(AOCError.RuntimeError(message))
      halted = true
      None

    def read(address: Int): Option[Int] =
      if memory.indices.contains(address) then Some(memory(address))
      else fail(s"Invalid memory address $address")

    def write(address: Int, value: Int): Option[Unit] =
      if memory.indices.contains(address) then
        memory(address) = value
        Some(())
      else fail(s"Invalid write address $address")

    while !halted do
      read(pc).foreach:
        case 1 =>
          for
            leftAddress <- read(pc + 1)
            rightAddress <- read(pc + 2)
            targetAddress <- read(pc + 3)
            left <- read(leftAddress)
            right <- read(rightAddress)
            _ <- write(targetAddress, left + right)
          yield pc += 4
        case 2 =>
          for
            leftAddress <- read(pc + 1)
            rightAddress <- read(pc + 2)
            targetAddress <- read(pc + 3)
            left <- read(leftAddress)
            right <- read(rightAddress)
            _ <- write(targetAddress, left * right)
          yield pc += 4
        case 99 =>
          halted = true
        case opcode =>
          fail(s"Unknown opcode $opcode at position $pc")

    failure match
      case Some(error) => Left(error)
      case None => Right(memory)

  private def output(program: Input): Either[AOCError, Int] =
    run(program).flatMap:
      _.headOption.toRight(AOCError.RuntimeError("Program produced no output"))

  private def findNounAndVerb(program: Input, goal: Int): Option[Int] =
    Iterator
      .range(0, 100)
      .flatMap(noun => Iterator.range(0, 100).map(verb => noun -> verb))
      .find((noun, verb) => patched(program, noun, verb).flatMap(output).contains(goal))
      .map((noun, verb) => 100 * noun + verb)

  override def part1(program: Input): EResult =
    patched(program, 12, 2).flatMap(output)

  override def part2(program: Input): EResult =
    findNounAndVerb(program, Goal)
      .toRight(AOCError.RuntimeError(s"No noun and verb produce $Goal"))

  override val tests: List[TestCase] = List(
    TestCase(
      "Patched alarm program",
      Array
        .fill(100)(0)
        .updated(0, 1)
        .updated(3, 0)
        .updated(4, 99)
        .updated(12, 40)
        .updated(99, Goal - 1)
        .mkString(","),
      Some(42) -> Some(99)
    ),
  )

  override val expected: ExpectedResult =
    Some(5434663) -> Some(4559)

@main def run(): Unit = Day02.runStandalone

//Year 2019 Day 02: 1202 Program Alarm
//   === TEST: Patched alarm program ===
// [V] Part 1: 42
// [V] Part 2: 99
//
//=== Running on Real Data ===
//Year 2019 Day 02: 1202 Program Alarm
//     Parse : [ 2.13ms |  367,79KB ]
// [V] Part 1: [ 2.88ms |  343,57KB ] -> 5434663
// [V] Part 2: [ 86.2ms |   24,48MB ] -> 4559
