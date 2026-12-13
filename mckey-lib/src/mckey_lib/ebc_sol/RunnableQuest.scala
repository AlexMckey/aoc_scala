package mckey_lib.ebc_sol

import mckey_lib.ebc_sol.execution.{PartInputs, PartTestResult, QuestExecution, QuestResult, QuestRunner}
import mckey_lib.ebc_sol.input.{Config, defaultConfig}

/** Run helpers for a pure quest definition. */
trait RunnableQuest extends QuestSpec:

  /** Runs the declared parts on the given strings. Does not touch the input files. */
  final def run(inputs: PartInputs): QuestResult =
    QuestExecution.run(this, inputs)

  final def test(): List[PartTestResult] =
    QuestExecution.test(this)

  final def runAllParts(using config: Config = defaultConfig): Unit =
    QuestRunner.runStandalone(this, config)

  /** Runs one part: its samples, then its own input file. */
  final def runPart(partNo: Int)(using config: Config = defaultConfig): Unit =
    QuestRunner.runPartStandalone(this, partNo, config)
