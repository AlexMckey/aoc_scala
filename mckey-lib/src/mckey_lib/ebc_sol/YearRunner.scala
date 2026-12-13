package mckey_lib.ebc_sol

import mckey_lib.ebc_sol.execution.QuestRunner
import mckey_lib.ebc_sol.input.Config

/** Runs every registered quest of one Everybody Codes event. */
abstract class YearRunner(val year: Year, config: Config):

  def quests: List[RunnableQuest]

  final def runAll(): Unit =
    QuestRunner.runYear(year, quests, config)
