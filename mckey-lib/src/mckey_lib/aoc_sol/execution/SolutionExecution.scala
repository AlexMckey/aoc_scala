package mckey_lib.aoc_sol.execution

import mckey_lib.aoc_sol.SolSpec
import mckey_lib.parser.toEResult

private[aoc_sol] object SolutionExecution:

  def run[Input](solution: SolSpec[Input], input: String): SolutionResult =
    val (parsedData, parseTime, parseMemory) =
      timeAndMemory(solution.parse(input).toEResult)
    val (part1Result, part1Time, part1Memory) =
      timeAndMemory(parsedData.flatMap(solution.part1))
    val (part2Result, part2Time, part2Memory) =
      timeAndMemory(parsedData.flatMap(solution.part2))

    SolutionResult(
      id = solution.id,
      parsing = PerformanceMetrics(parseTime, parseMemory),
      res1 = PartResult(
        1,
        PerformanceMetrics(part1Time, part1Memory),
        part1Result,
        solution.expected.part1
      ),
      res2 = PartResult(
        2,
        PerformanceMetrics(part2Time, part2Memory),
        part2Result,
        solution.expected.part2
      )
    )

  def test[Input](solution: SolSpec[Input]): List[SolutionResult] =
    solution.tests.map: testCase =>
      val parsedData = solution.parse(testCase.testInput).toEResult
      val part1Result = parsedData.flatMap(solution.part1)
      val part2Result = parsedData.flatMap(solution.part2)

      SolutionResult(
        id = solution.id.copy(title = s"${solution.id.title} - ${testCase.testName}"),
        parsing = PerformanceMetrics.zero,
        res1 = PartResult(1, PerformanceMetrics.zero, part1Result, testCase.expected.part1),
        res2 = PartResult(2, PerformanceMetrics.zero, part2Result, testCase.expected.part2)
      )
