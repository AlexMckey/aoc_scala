package mckey_lib.aoc_sol

import mckey_lib.aoc_sol.execution.PerformanceMetrics
import mckey_lib.aoc_sol.execution.PartStatus
import mckey_lib.parser.{Parse, ParseError, Parsed}
import utest.*

object SolutionExecutionTest extends TestSuite:

  private object SampleSolution extends AoCSol[Int]:
    override val id: SolId = SolId(2025, 1, "Sample")

    override val tests: List[TestCase] =
      List(TestCase("example", "21", Some(42) -> Some(63)))

    override val expected: ExpectedResult =
      Some(84) -> Some(126)

    override def part1(data: Int): EResult =
      Right(data * 2)

    override def part2(data: Int): EResult =
      Right(data * 3)

  val tests = Tests:
    test("toEResult converts ParseError to AOCError.ParseError"):
      val parsed: Parsed[Int] = Left(ParseError("bad input").inField("line[0]"))

      assert(parsed.toEResult == Left(AOCError.ParseError("parse error (line[0]): bad input")))

    test("run uses automatic Parse[Int] and solution expectations"):
      val result = SampleSolution.run("42")

      assert(result.id == SampleSolution.id)
      assert(result.res1.result == Right(84))
      assert(result.res1.expected == Some(84))
      assert(result.res2.result == Right(126))
      assert(result.res2.expected == Some(126))
      assert(result.parsing.executionTime >= 0L)

    test("test uses test case expectations"):
      val results = SampleSolution.test()

      assert(results.length == 1)
      val result = results.head
      assert(result.id.title == "Sample - example")
      assert(result.res1.result == Right(42))
      assert(result.res1.expected == Some(42))
      assert(result.res2.result == Right(63))
      assert(result.res2.expected == Some(63))
      assert(result.parsing == PerformanceMetrics.zero)

    test("parse failure skips solution parts"):
      var partCalls = 0

      val solution = new AoCSol[Int]:
        override val id: SolId = SolId(2025, 2)

        override def part1(data: Int): EResult =
          partCalls += 1
          Right(data)

        override def part2(data: Int): EResult =
          partCalls += 1
          Right(data)

      val result = solution.run("not-an-int")

      assert(result.res1.result.isLeft)
      assert(result.res2.result.isLeft)
      assert(partCalls == 0)

    test("AutoParse.missing hints at List[Line] instead of List[String]"):
      val err = summon[AutoParse[List[String]]].parse("a\nb").swap.toOption.get
      assert(err.message.contains("List[Line]"))
      assert(err.message.contains("Parse[String]"))

    test("override parse is used instead of automatic Parse"):
      val solution = new AoCSol[List[Int]]:
        override val id: SolId = SolId(2025, 5)
        override def parse(input: String): Parsed[List[Int]] =
          summon[Parse[Int]].sepBy(";").parse(input)
        override def part1(data: List[Int]): EResult = Right(data.sum)
        override def part2(data: List[Int]): EResult = Right(data.length)

      val result = solution.run("1;2;3")
      assert(result.res1.result == Right(6))
      assert(result.res2.result == Right(3))

    test("part status distinguishes verified, unverified, unsolved, and failed results"):
      assert(SampleSolution.run("42").res1.status == PartStatus.Passed)

      val unverified = new AoCSol[Int]:
        override val id: SolId = SolId(2025, 3)
        override def part1(data: Int): EResult = Right(data)
        override def part2(data: Int): EResult = Left(AOCError.Unsolved())

      val result = unverified.run("7")

      assert(result.res1.status == PartStatus.Unverified)
      assert(result.res2.status == PartStatus.Unsolved)
      assert(!result.res1.succeed)
      assert(!result.res2.succeed)

      val failed = new AoCSol[Int]:
        override val id: SolId = SolId(2025, 4)
        override val expected: ExpectedResult = Some(1) -> Some(2)
        override def part1(data: Int): EResult = Right(99)
        override def part2(data: Int): EResult = Left(AOCError.RuntimeError("boom"))

      val failedResult = failed.run("7")

      assert(failedResult.res1.status == PartStatus.Failed)
      assert(failedResult.res2.status == PartStatus.Error)
