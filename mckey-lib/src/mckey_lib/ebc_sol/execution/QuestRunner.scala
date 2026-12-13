package mckey_lib.ebc_sol.execution

import mckey_lib.aoc_sol.execution.PerformanceMetrics
import mckey_lib.ebc_sol.{EbcError, PartSpec, RunnableQuest, Year}
import mckey_lib.ebc_sol.input.{Config, Loader}

import scala.util.Try

private[ebc_sol] object QuestRunner:

  def runStandalone(quest: RunnableQuest, config: Config): Unit =
    Output.printTest(quest.test())
    println("\n=== Running on Real Data ===")
    Output.printReal(runQuest(quest, config))

  /** Tests and real input for one part. The other part files are not read. */
  def runPartStandalone(quest: RunnableQuest, partNo: Int, config: Config): Unit =
    Output.printTest(QuestExecution.testPart(quest, partNo))
    println("\n=== Running on Real Data ===")
    Output.printReal(QuestResult(quest.id, List(runOne(quest, partNo, config))))

  def runYear(year: Year, quests: List[RunnableQuest], config: Config): Unit =
    val testResults = quests.flatMap(_.test())
    Output.printYearTestSummary(year, quests.length, testResults)
    if quests.nonEmpty then Output.printYearTable(quests.map(runQuest(_, config)))

  private[ebc_sol] def runQuest(quest: RunnableQuest, config: Config): QuestResult =
    val loader = Loader(config)
    QuestResult(
      quest.id,
      quest.parts.map((partNo, part) => runPart(quest, partNo, part, loader, config))
    )

  private[ebc_sol] def runOne(quest: RunnableQuest, partNo: Int, config: Config): PartRun =
    runPart(quest, partNo, QuestExecution.partAt(quest, partNo), Loader(config), config)

  private def runPart(
      quest: RunnableQuest,
      partNo: Int,
      part: PartSpec,
      loader: Loader,
      config: Config
  ): PartRun =
    loader.load(quest.id.year, quest.id.quest, partNo) match
      case Left(error) => failed(partNo, part, error)
      case Right(input) =>
        if config.debug then QuestExecution.measure(partNo, part, input)
        else
          Try(QuestExecution.measure(partNo, part, input))
            .toEither
            .fold(ex => failed(partNo, part, runtimeError(quest, partNo, ex)), identity)

  private def failed(partNo: Int, part: PartSpec, error: EbcError): PartRun =
    PartRun(
      partNo,
      PerformanceMetrics.zero,
      PerformanceMetrics.zero,
      Left(error),
      part.expected,
      ran = false
    )

  private def runtimeError(quest: RunnableQuest, partNo: Int, ex: Throwable): EbcError =
    val message = Option(ex.getMessage).filter(_.nonEmpty).getOrElse("<no message>")
    val alt = if quest.id.altId.isEmpty then "" else s" (${quest.id.altId})"
    EbcError.RuntimeError(
      f"Quest ${quest.id.quest}%02d$alt part $partNo: ${ex.getClass.getSimpleName}: $message"
    )
