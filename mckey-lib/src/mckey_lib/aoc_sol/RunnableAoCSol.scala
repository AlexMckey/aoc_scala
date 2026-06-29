package mckey_lib.aoc_sol

import mckey_lib.aoc_sol.execution.{SolutionExecution, SolutionResult, SolutionRunner}
import mckey_lib.aoc_sol.input.{Config, defaultConfig}

/** Advent of Code run helpers for a pure solution definition. */
trait RunnableAoCSol[Input] extends SolSpec[Input]:

  final def run(input: String): SolutionResult =
    SolutionExecution.run(this, input)

  final def test(): List[SolutionResult] =
    SolutionExecution.test(this)

  final def runStandalone(using config: Config = defaultConfig): Unit =
    SolutionRunner.runStandalone(this, config)
