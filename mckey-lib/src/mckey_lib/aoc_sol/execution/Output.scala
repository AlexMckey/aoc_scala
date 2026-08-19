package mckey_lib.aoc_sol.execution

import mckey_lib.aoc_sol.{AOCError, SolId, Year}

import scala.Console.{BLACK_B, BLUE, BOLD, CYAN, GREEN, MAGENTA, RED, RESET, WHITE, YELLOW}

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
    val (value, unit, color) = mb match
      case mb if mb > 100 => (mb, "MB", RED)
      case mb if mb > 10  => (mb, "MB", YELLOW)
      case mb if mb > 1   => (mb, "MB", WHITE)
      case _              => (mb * 1024, "KB", GREEN)
    s"$color${f"$value%.2f"}$unit$RESET"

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
    part.result match
      case Right(value) => value.toString
      case Left(error)  => errorMessage(error)

  private def errorMessage(error: AOCError): String =
    error match
      case AOCError.Unsolved(msg)      => msg
      case AOCError.ParseError(msg)    => msg
      case AOCError.RuntimeError(msg)  => msg
      case AOCError.DataLoadError(msg) => msg

  private def formatResult(part: PartResult, color: String = GREEN): String =
    val text = plainResult(part)
    if part.result.isLeft then s"$RED$BOLD$text$RESET"
    else s"$color$BOLD$text$RESET"

  private def formatStatusMark(parts: PartResult*): String =
    val statuses = parts.map(_.status)
    val (mark, color) = aggregateStatus(statuses)

    s"[$color$mark$RESET]"

  private def aggregateStatus(statuses: Seq[PartStatus]): (String, String) =
    if statuses.exists(isFailedStatus) then ("X", RED)
    else if statuses.exists(isUnknownStatus) then ("?", MAGENTA)
    else if statuses.nonEmpty && statuses.forall(_ == PartStatus.Passed) then ("V", GREEN)
    else ("?", MAGENTA)

  private def isPassed(result: SolutionResult): Boolean =
    result.res1.status == PartStatus.Passed && result.res2.status == PartStatus.Passed

  private def isFailed(result: SolutionResult): Boolean =
    isFailedStatus(result.res1.status) || isFailedStatus(result.res2.status)

  private def isUnknown(result: SolutionResult): Boolean =
    !isPassed(result) && !isFailed(result)

  private def isFailedStatus(status: PartStatus): Boolean =
    status == PartStatus.Failed || status == PartStatus.Error

  private def isUnknownStatus(status: PartStatus): Boolean =
    status == PartStatus.Unverified || status == PartStatus.Unsolved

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
    val passedTests = results.count(isPassed)
    val failedTests = results.count(isFailed)
    val unknownTests = results.count(isUnknown)
    println(s"${BLUE}Validation Results:$RESET")
    println(s"  Total: $passedTests/$totalTests passed")
    if failedTests == 0 && unknownTests == 0 then
      println(s"  $GREEN[V] All tests passed!$RESET")
    else if failedTests > 0 then
      println(s"  $RED[X] $failedTests failed$RESET")
    if unknownTests > 0 then
      println(s"  $MAGENTA[?] $unknownTests unverified or unsolved$RESET")

  private def printTestPart(part: PartResult): Unit =
    println(s" ${formatStatusMark(part)} Part ${part.part}: ${formatResult(part, BLUE)}")

  def printYearTestSummary(year: Year, totalSolutions: Int, results: List[SolutionResult]): Unit =
    val totalTests = results.length
    val passedTests = results.count(isPassed)
    val failedTests = results.count(isFailed)
    val unknownTests = results.count(isUnknown)

    println(s"$CYAN*** Advent of Code $year ***$RESET")
    println()
    println(s"$CYAN*** Advent of Code $year - $TestsSummaryTitle ***$RESET")
    println(s"Solutions : $totalSolutions")
    println(s"Tests     : $passedTests/$totalTests passed")

    if failedTests == 0 && unknownTests == 0 then println(s"Status    : $GREEN[V] All tests passed$RESET")
    else
      if failedTests > 0 then println(s"Status    : $RED[X] $failedTests failed$RESET")
      if unknownTests > 0 then println(s"Status    : $MAGENTA[?] $unknownTests unverified or unsolved$RESET")
    println()

  def printYearTable(results: List[SolutionResult]): Unit =
    if results.isEmpty then return
    val year = results.head.id.year
    println("=" * SeparatorLength)
    println(s"$CYAN*** Advent of Code $year - $RealRunsTitle ***$RESET")
    println()
    println(s"$BOLD| Day | Alt   | Title                    | Correct | Total Time | Memory Used | Part1 Result | Part2 Result |$RESET")
    println(s"$BOLD|-----|-------|--------------------------|---------|------------|-------------|--------------|--------------|$RESET")


    results.foreach: result =>
      val dayStr = padLeft(result.id.day.toString, 3)
      val altStr = padRight(result.id.altId.take(5), 5)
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
    val text = plainResult(part).take(12)
    if part.result.isLeft then s"$RED$BOLD$text$RESET"
    else s"$GREEN$BOLD$text$RESET"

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
