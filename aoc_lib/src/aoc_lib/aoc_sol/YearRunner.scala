package aoc_lib.aoc_sol

// Простой раннер для запуска всех решений одного года.

abstract class YearRunner(val year: Year, config: Config):

  def solutions: List[AoCSol[?]]

  def runAll(): Unit =
    runAllTests()
    runAllSolutions()

  private def runAllTests(): Unit =
    Output.printYearTestSummary(year, solutions.length, solutions.flatMap(_.test()))

  private def runAllSolutions(): Unit =
    Output.printYearTable(solutions.map(runRealSolution))

  private def runRealSolution(solution: AoCSol[?]): SolutionResult =
    RunSupport.loadRealInput(solution, config)
      .flatMap(input => RunSupport.runReal(solution, input))
      .fold(error => RunSupport.failedResult(solution, error), identity)

