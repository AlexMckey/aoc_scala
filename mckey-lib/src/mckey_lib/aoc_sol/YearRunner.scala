package mckey_lib.aoc_sol

import mckey_lib.aoc_sol.execution.SolutionRunner
import mckey_lib.aoc_sol.input.Config

/** Runs all registered solutions for one Advent of Code year. */
abstract class YearRunner(val year: Year, config: Config):

  def solutions: List[RunnableAoCSol[?]]

  final def runAll(): Unit =
    SolutionRunner.runYear(year, solutions, config)
