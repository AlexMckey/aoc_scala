package mckey_lib.ebc_sol.execution

import mckey_lib.aoc_sol.execution.{PerformanceMetrics, timeAndMemory}
import mckey_lib.ebc_sol.{PartSpec, PartTest, QuestSpec, toEResult}

private[ebc_sol] object QuestExecution:

  def run(quest: QuestSpec, inputs: PartInputs): QuestResult =
    QuestResult(
      quest.id,
      quest.parts.map: (partNo, part) =>
        val input = partNo match
          case 1 => inputs.part1
          case 2 => inputs.part2
          case _ => inputs.part3
        measure(partNo, part, input)
    )

  def test(quest: QuestSpec): List[PartTestResult] =
    quest.parts.flatMap: (partNo, part) =>
      part.tests.map(checked(quest, partNo, part, _))

  def testPart(quest: QuestSpec, partNo: Int): List[PartTestResult] =
    val part = partAt(quest, partNo)
    part.tests.map(checked(quest, partNo, part, _))

  /** Times parse and solve. A parse error does not call solve. */
  private[ebc_sol] def measure(partNo: Int, part: PartSpec, input: String): PartRun =
    val (parsed, parseTime, parseMemory) =
      timeAndMemory(part.parse(input).toEResult)
    val (solved, solveTime, solveMemory) =
      parsed match
        case Left(error) =>
          (Left(error), 0L, 0L)
        case Right(data) =>
          val (result, time, memory) = timeAndMemory(part.solve(data))
          (result, time, memory)

    PartRun(
      partNo,
      PerformanceMetrics(parseTime, parseMemory),
      PerformanceMetrics(solveTime, solveMemory),
      solved,
      part.expected,
      ran = true
    )

  private[ebc_sol] def partAt(quest: QuestSpec, partNo: Int): PartSpec =
    if partNo < 1 || partNo > 3 then
      throw IllegalArgumentException(s"Part must be 1, 2, or 3, got $partNo")
    quest.parts.collectFirst { case (`partNo`, part) => part }.getOrElse(
      throw IllegalArgumentException(s"Part $partNo is not defined")
    )

  private def checked(
      quest: QuestSpec,
      partNo: Int,
      part: PartSpec,
      testCase: PartTest
  ): PartTestResult =
    val result = part.parse(testCase.input).toEResult.flatMap(part.solve)
    PartTestResult(
      quest.id,
      testCase.name,
      PartRun(
        partNo,
        PerformanceMetrics.zero,
        PerformanceMetrics.zero,
        result,
        testCase.expected,
        ran = true
      )
    )
