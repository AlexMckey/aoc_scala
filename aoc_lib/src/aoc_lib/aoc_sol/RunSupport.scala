package aoc_lib.aoc_sol

import scala.util.Try

private[aoc_sol] object RunSupport:

  def loadRealInput(solution: AoCSol[?], config: Config): Either[AOCError, String] =
    new Loader(config).loadData(solution.id.year, solution.id.day).flatMap:
      case input: String => Right(input)
      case _             => Left(AOCError.DataLoadError("Expected input as String"))

  def runReal(solution: AoCSol[?], input: String): Either[AOCError, SolutionResult] =
    Try(solution.run(input))
      .toEither
      .left
      .map(_ => AOCError.RuntimeError(s"Day ${solution.id.day}: Error running solution!!!"))

  def failedResult(solution: AoCSol[?], error: AOCError): SolutionResult =
    SolutionResult(
      id = solution.id,
      parsing = PerformanceMetrics.zero,
      res1 = PartResult(1, PerformanceMetrics.zero, Left(error), solution.Expected.part1),
      res2 = PartResult(2, PerformanceMetrics.zero, Left(error), solution.Expected.part2),
      isTestCase = false
    )