package mckey_lib.aoc_sol.execution

import mckey_lib.aoc_sol.{AOCError, EResult, Result, SolId}

case class PerformanceMetrics(executionTime: Long, memoryUsage: Long)

object PerformanceMetrics:
  val zero: PerformanceMetrics = PerformanceMetrics(0L, 0L)

enum PartStatus derives CanEqual:
  case Passed
  case Failed
  case Unverified
  case Unsolved
  case Error

case class PartResult(
  part: Int,
  performance: PerformanceMetrics,
  result: EResult,
  expected: Option[Result]
):
  def status: PartStatus =
    result match
      case Right(value) =>
        expected match
          case Some(expectedValue) if expectedValue == value => PartStatus.Passed
          case Some(_)                                      => PartStatus.Failed
          case None                                         => PartStatus.Unverified
      case Left(AOCError.Unsolved(_)) => PartStatus.Unsolved
      case Left(_)                    => PartStatus.Error

  def succeed: Boolean =
    status == PartStatus.Passed

case class SolutionResult(
  id: SolId,
  parsing: PerformanceMetrics,
  res1: PartResult,
  res2: PartResult
)
