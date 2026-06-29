package mckey_lib.aoc_sol.execution

import mckey_lib.aoc_sol.{AOCError, RunnableAoCSol, Year}
import mckey_lib.aoc_sol.execution.Output.{printError, printReal, printTest}
import mckey_lib.aoc_sol.input.{Config, Loader}

import scala.util.Try

private[aoc_sol] object SolutionRunner:

  def runStandalone[Input](solution: RunnableAoCSol[Input], config: Config): Unit =
    printTest(solution.test())
    println("\n=== Running on Real Data ===")

    runReal(solution, config)
      .fold(printError, printReal)

  def runYear(
      year: Year,
      solutions: List[RunnableAoCSol[?]],
      config: Config
  ): Unit =
    val testResults = solutions.flatMap(_.test())
    Output.printYearTestSummary(year, solutions.length, testResults)
    Output.printYearTable(solutions.map(resultOrFailure(_, config)))

  private def resultOrFailure(
      solution: RunnableAoCSol[?],
      config: Config
  ): SolutionResult =
    runReal(solution, config)
      .fold(error => failedResult(solution, error), identity)

  private def runReal(
      solution: RunnableAoCSol[?],
      config: Config
  ): Either[AOCError, SolutionResult] =
    loadRealInput(solution, config)
      .flatMap(input => executeSafely(solution, input, config))

  private def loadRealInput(
      solution: RunnableAoCSol[?],
      config: Config
  ): Either[AOCError, String] =
    new Loader(config).loadData(solution.id.year, solution.id.day).flatMap:
      case input: String => Right(input)
      case _             => Left(AOCError.DataLoadError("Expected input as String"))

  private def executeSafely(
      solution: RunnableAoCSol[?],
      input: String,
      config: Config
  ): Either[AOCError, SolutionResult] =
    if config.debug then Right(solution.run(input))
    else
      Try(solution.run(input))
        .toEither
        .left
        .map: ex =>
          val message = Option(ex.getMessage).filter(_.nonEmpty).getOrElse("<no message>")
          AOCError.RuntimeError(
            s"Day ${solution.id.day}: ${ex.getClass.getSimpleName}: $message"
          )

  private def failedResult(solution: RunnableAoCSol[?], error: AOCError): SolutionResult =
    SolutionResult(
      id = solution.id,
      parsing = PerformanceMetrics.zero,
      res1 = PartResult(1, PerformanceMetrics.zero, Left(error), solution.expected.part1),
      res2 = PartResult(2, PerformanceMetrics.zero, Left(error), solution.expected.part2)
    )
