package aoc_lib.aoc_sol

import aoc_lib.common.inMB
import aoc_lib.aoc_sol.AOCError

import scala.Console.{BLACK_B, BLUE, BOLD, CYAN, GREEN, MAGENTA, RED, RESET, WHITE, YELLOW}

export aoc_lib.aoc_sol.Output.{printError, printReal, printTest, printTestSummary, printYearTable, printYearTestSummary}

object Output:
  private val SeparatorLength = 60
  private val RealRunsTitle = "Real data runs"
  private val TestsSummaryTitle = "Tests summary"
  private val PerformanceTimeWidth = 6
  private val PerformanceMemoryWidth = 9
  private val AnsiRegex = "\u001b\\[[;\\d]*m".r

  def printError(error: AOCError): Unit =
    val str = error match
      case AOCError.Unsolved(msg)      => s"${YELLOW}Unsolved: $msg"
      case AOCError.ParseError(msg)    => s"${RED}Parse Error: $msg"
      case AOCError.RuntimeError(msg)  => s"${RED}Runtime Error: $msg"
      case AOCError.DataLoadError(msg) => s"${RED}Data Load Error: $msg"
    println(s"$RESET[ERROR] $str$RESET")

  private def formatTime(timeNanos: Long): String =
    val ms = timeNanos.toDouble / 1000000
    val (took, unit, color) = ms match
      case ms if ms > 1000 => ((ms / 1000).toString, "s", RED)
      case ms if ms > 100  => (ms.toString, "ms", YELLOW)
      case ms              => (ms.toString, "ms", WHITE)
    s"$color${"%-3.4s".format(took)}$unit$RESET"

  private def formatMemory(memory: Long): String =
    val mb = memory.inMB
    val (took, unit, color) = mb match
      case mb if mb > 100 => (mb.toString, "MB", RED)
      case mb if mb > 10  => (mb.toString, "MB", YELLOW)
      case mb if mb > 1   => (mb.toString, "MB", WHITE)
      case _              => ((mb * 1024).toString, "KB", GREEN)
    s"$color${"%-3.2f".format(took.toDouble)}$unit$RESET"

  private def formatPerformance(perf: PerformanceMetrics): String =
    val time = padLeft(formatTime(perf.executionTime), PerformanceTimeWidth)
    val memory = padLeft(formatMemory(perf.memoryUsage), PerformanceMemoryWidth)
    s"[ $time | $memory ]"


  private def formatHeader(
                    id: SolId,
                    title: Option[String] = None,
                    includeYear: Boolean = true
                  ): String =
    val yearPrefix = if includeYear then s"Year $CYAN${id.year}$RESET " else ""
    val day = f"Day $CYAN${id.day}%02d$RESET"
    val alt = if id.altId.isEmpty then "" else s" $WHITE${id.altId}$RESET"
    val titleText = title.getOrElse(id.title)

    s"$yearPrefix$day$alt: $BLUE$BOLD$titleText$RESET"

  private def plainResult(part: PartResult): String =
    part.result.getOrElse("").toString

  private def formatResult(part: PartResult, color: String = GREEN): String =
    s"$color$BOLD${plainResult(part)}$RESET"

  private def formatStatusMark(parts: PartResult*): String =
    val statuses = parts.map: part =>
      part.result match
        case Left(AOCError.Unsolved(_)) => ("?", YELLOW)
        case Left(_) => ("X", RED)
        case Right(value) if part.expected.contains(value) => ("V", GREEN)
        case Right(_) if part.expected.isDefined => ("X", RED)
        case Right(_) => (" ", RESET)

    val (mark, color) =
      if statuses.exists(_._1 == "X") then ("X", RED)
      else if statuses.exists(_._1 == "?") then ("?", YELLOW)
      else if statuses.nonEmpty && statuses.forall(_._1 == "V") then ("V", GREEN)
      else (" ", RESET)

    s"[$color$mark$RESET]"

  def printReal(result: SolutionResult): Unit =
    println(formatHeader(result.id))
    println(s"     ${MAGENTA}Parse :$RESET ${formatPerformance(result.parsing)}")
    printRealPart(result.res1)
    printRealPart(result.res2)

  private def printRealPart(part: PartResult): Unit =
    println(s" ${formatStatusMark(part)} ${MAGENTA}Part ${part.part}:$RESET ${formatPerformance(part.performance)} -> ${formatResult(part)}")

  def printTest(results: List[SolutionResult]): Unit =
    if results.nonEmpty then
      val first = results.head
      val title = first.id.title.split(" - ").head
      println(formatHeader(first.id, title = Some(title)))

      results.foreach: result =>
        println(s"$BLACK_B$MAGENTA   === TEST: $YELLOW${result.id.title.split(" - ").last}$RESET$BLACK_B$MAGENTA ===   $RESET")
        printTestPart(result.res1)
        printTestPart(result.res2)

  def printTestSummary(results: List[SolutionResult]): Unit =
    val totalTests = results.length
    val passedTests = results.count(r => r.res1.succeed && r.res2.succeed)
    println(s"${BLUE}Validation Results:$RESET")
    println(s"  Total: $passedTests/$totalTests passed")
    if passedTests == totalTests then
      println(s"  $GREEN[V] All tests passed!$RESET")
    else
      println(s"  $RED[X] Some tests failed$RESET")

  private def printTestPart(part: PartResult): Unit =
    println(s" ${formatStatusMark(part)} Part ${part.part}: ${formatResult(part, BLUE)}")

  def printYearTestSummary(year: Year, totalSolutions: Int, results: List[SolutionResult]): Unit =
    val totalTests = results.length
    val passedTests = results.count(r => r.res1.succeed && r.res2.succeed)
    val failedTests = totalTests - passedTests

    println(s"$CYAN*** Advent of Code $year ***$RESET")
    println()
    println(s"$CYAN*** Advent of Code $year - $TestsSummaryTitle ***$RESET")
    println(s"Solutions : $totalSolutions")
    println(s"Tests     : $passedTests/$totalTests passed")

    if failedTests == 0 then println(s"Status    : $GREEN[V] All tests passed$RESET")
    else println(s"Status    : $RED[X] $failedTests failed$RESET")
    println()

  def printYearTable(results: List[SolutionResult]): Unit =
    if results.isEmpty then return
    val year = results.head.id.year
    println("=" * SeparatorLength)
    println(s"$CYAN*** Advent of Code $year - $RealRunsTitle ***$RESET")
    println()
    println(s"$BOLD| Day | Alt | Title                    | Correct | Total Time | Memory Used | Part1 Result | Part2 Result |$RESET")
    println(s"$BOLD|-----|-----|--------------------------|---------|------------|-------------|--------------|--------------|$RESET")


    results.foreach: result =>
      val dayStr = padLeft(result.id.day.toString, 3)
      val altStr = padRight(result.id.altId.take(3), 3)
      val titleStr = padRight(result.id.title.take(24), 24)
      val isCorrect = padCenter(formatStatusMark(result.res1, result.res2), 7)
      val totalTime = result.parsing.executionTime + result.res1.performance.executionTime + result.res2.performance.executionTime
      val totalTimeStr = padLeft(formatPlainTime(totalTime), 10)
      val part1Str = padLeft(formatTableResult(result.res1), 12)
      val part2Str = padLeft(formatTableResult(result.res2), 12)

      val maxMemory = List(

        result.parsing.memoryUsage,
        result.res1.performance.memoryUsage,
        result.res2.performance.memoryUsage
      ).max
      val memoryMb = maxMemory.inMB
      val memoryStr =
        if memoryMb >= 1 then padLeft(f"$memoryMb%.2fMB", 11)
        else padLeft(f"${memoryMb * 1024}%.0fKB", 11)

      println(s"| $dayStr | $altStr | $titleStr | $isCorrect | $totalTimeStr | $memoryStr | $part1Str | $part2Str |")

    println()

  private def formatTableResult(part: PartResult): String =
    s"$GREEN$BOLD${plainResult(part).take(12)}$RESET"

  private def formatPlainTime(timeNanos: Long): String =
    val ms = timeNanos.toDouble / 1000000
    if ms > 1000 then f"${ms / 1000}%.2fs" else f"$ms%.2fms"


  private def padRight(value: String, width: Int): String =
    value + " " * math.max(0, width - visibleLength(value))

  private def padLeft(value: String, width: Int): String =
    " " * math.max(0, width - visibleLength(value)) + value

  private def padCenter(value: String, width: Int): String =
    val spaces = math.max(0, width - visibleLength(value))
    val left = spaces / 2
    val right = spaces - left
    " " * left + value + " " * right

  private def visibleLength(value: String): Int =
    AnsiRegex.replaceAllIn(value, "").length
