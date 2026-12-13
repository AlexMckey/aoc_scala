package mckey_lib.ebc_sol.execution

import mckey_lib.aoc_sol.execution.PerformanceMetrics
import mckey_lib.ebc_sol.{EResult, EbcError, QuestId, Result}

enum PartStatus derives CanEqual:
  case Passed
  case Failed
  case Unverified
  case Unsolved
  case Error

/** One part after its own load, parse, and solve.
  *
  * `ran` is false when the part stopped before parse: the input file was
  * missing, or solve threw. Parse and solve timings are then zero and are not
  * printed.
  */
case class PartRun(
  part: Int,
  parsing: PerformanceMetrics,
  solving: PerformanceMetrics,
  result: EResult,
  expected: Option[Result],
  ran: Boolean
):
  def status: PartStatus =
    result match
      case Right(value) =>
        expected match
          case Some(expectedValue) if expectedValue == value => PartStatus.Passed
          case Some(_)                                       => PartStatus.Failed
          case None                                          => PartStatus.Unverified
      case Left(EbcError.Unsolved(_)) => PartStatus.Unsolved
      case Left(_)                    => PartStatus.Error

  def succeed: Boolean =
    status == PartStatus.Passed

case class QuestResult(id: QuestId, parts: List[PartRun])

case class PartTestResult(id: QuestId, testName: String, run: PartRun)

/** In-memory inputs for [[mckey_lib.ebc_sol.RunnableQuest.run]]. One string per part slot.
  *
  * A string for a part the quest does not declare is ignored.
  */
case class PartInputs(part1: String, part2: String, part3: String)
