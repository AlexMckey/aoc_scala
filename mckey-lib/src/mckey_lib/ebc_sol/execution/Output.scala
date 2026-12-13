package mckey_lib.ebc_sol.execution

import mckey_lib.aoc_sol.execution.{PerformanceMetrics, inMB}
import mckey_lib.ebc_sol.{EbcError, QuestId, Year}

import scala.Console.{BLACK_B, BLUE, BOLD, CYAN, GREEN, MAGENTA, RED, RESET, WHITE, YELLOW}

object Output:
  private val SeparatorLength = 60
  private val RealRunsTitle = "Real data runs"
  private val TestsSummaryTitle = "Tests summary"
  private val PerformanceTimeWidth = 6
  private val PerformanceMemoryWidth = 9
  private val AnsiRegex = "\u001b\\[[;\\d]*m".r

  def printError(error: EbcError): Unit =
    println(s"$RESET[ERROR] ${coloredError(error)}$RESET")

  def printReal(result: QuestResult): Unit =
    println(formatHeader(result.id))
    result.parts.foreach(printRealPart)

  def printTest(results: List[PartTestResult]): Unit =
    if results.nonEmpty then
      println(formatHeader(results.head.id))
      results.foreach: result =>
        val name = result.testName
        println(
          s"$BLACK_B$MAGENTA   === TEST: ${YELLOW}Part ${result.run.part} $name$RESET$BLACK_B$MAGENTA ===   $RESET"
        )
        printTestPart(result.run)

  def printYearTestSummary(year: Year, totalQuests: Int, results: List[PartTestResult]): Unit =
    val totalTests = results.length
    val passedTests = results.count(isPassed)
    val failedTests = results.count(isFailed)
    val unknownTests = results.count(isUnknown)

    println(s"$CYAN*** Everybody Codes $year ***$RESET")
    println()
    println(s"$CYAN*** Everybody Codes $year - $TestsSummaryTitle ***$RESET")
    println(s"Quests : $totalQuests")
    if totalQuests == 0 then
      println("Status : no quests registered")
      println()
      return
    if totalTests == 0 then
      println("Tests  : none")
      println()
      return

    println(s"Tests  : $passedTests/$totalTests passed")
    if failedTests == 0 && unknownTests == 0 then println(s"Status : $GREEN[V] All tests passed$RESET")
    else
      if failedTests > 0 then println(s"Status : $RED[X] $failedTests failed$RESET")
      if unknownTests > 0 then println(s"Status : $MAGENTA[?] $unknownTests unverified or unsolved$RESET")
    println()

  def printYearTable(results: List[QuestResult]): Unit =
    if results.isEmpty then return
    val year = results.head.id.year
    println("=" * SeparatorLength)
    println(s"$CYAN*** Everybody Codes $year - $RealRunsTitle ***$RESET")
    println()
    println(
      s"$BOLD| Qst | Alt   | Title                    | Correct | Total Time | Memory Used | Part 1       | Part 2       | Part 3       |$RESET"
    )
    println(
      s"$BOLD|-----|-------|--------------------------|---------|------------|-------------|--------------|--------------|--------------|$RESET"
    )

    results.foreach: result =>
      val questStr = padLeft(result.id.quest.toString, 3)
      val altStr = padRight(result.id.altId.take(5), 5)
      val titleStr = padRight(result.id.title.take(24), 24)
      val isCorrect = padCenter(formatStatusMark(result.parts*), 7)
      val totalTime = result.parts.map(part => part.parsing.executionTime + part.solving.executionTime).sum
      val totalTimeStr = padLeft(formatPlainTime(totalTime), 10)
      val maxMemory = result.parts
        .flatMap(part => List(part.parsing.memoryUsage, part.solving.memoryUsage))
        .maxOption
        .getOrElse(0L)
      val memoryMb = maxMemory.inMB
      val memoryStr =
        if memoryMb >= 1 then padLeft(f"$memoryMb%.2fMB", 11)
        else padLeft(f"${memoryMb * 1024}%.0fKB", 11)
      val partStrs = (1 to 3).map: partNo =>
        result.parts.find(_.part == partNo) match
          case Some(part) => padLeft(formatTableResult(part), 12)
          case None       => padLeft("-", 12)

      println(
        s"| $questStr | $altStr | $titleStr | $isCorrect | $totalTimeStr | $memoryStr | ${partStrs.mkString(" | ")} |"
      )

    println()

  private def printRealPart(part: PartRun): Unit =
    val body =
      if part.ran then
        s"Parse ${formatPerformance(part.parsing)} Solve ${formatPerformance(part.solving)} -> ${formatResult(part)}"
      else formatResult(part)
    println(s" ${formatStatusMark(part)} ${MAGENTA}Part ${part.part}:$RESET $body")

  private def printTestPart(part: PartRun): Unit =
    println(s" ${formatStatusMark(part)} Part ${part.part}: ${formatResult(part, BLUE)}")

  private def formatHeader(id: QuestId): String =
    val yearPrefix = s"Year $CYAN${id.year}$RESET "
    val quest = f"Quest $CYAN${id.quest}%02d$RESET"
    val alt = if id.altId.isEmpty then "" else s" $WHITE${id.altId}$RESET"
    val title =
      if id.title.isEmpty then s"${MAGENTA}Quest ${id.quest}$RESET"
      else s"$BLUE$BOLD${id.title}$RESET"
    s"$yearPrefix$quest$alt: $title"

  private def formatPerformance(perf: PerformanceMetrics): String =
    val time = padLeft(formatTime(perf.executionTime), PerformanceTimeWidth)
    val memory = padLeft(formatMemory(perf.memoryUsage), PerformanceMemoryWidth)
    s"[ $time | $memory ]"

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

  private def formatResult(part: PartRun, color: String = GREEN): String =
    val text = plainResult(part)
    if part.result.isLeft then s"$RED$BOLD$text$RESET"
    else s"$color$BOLD$text$RESET"

  private def formatTableResult(part: PartRun): String =
    val text = plainResult(part).take(12)
    if part.result.isLeft then s"$RED$BOLD$text$RESET"
    else s"$GREEN$BOLD$text$RESET"

  private def plainResult(part: PartRun): String =
    part.result match
      case Right(value) => value.toString
      case Left(error)  => errorMessage(error)

  private def coloredError(error: EbcError): String =
    error match
      case EbcError.Unsolved(msg)      => s"${YELLOW}Unsolved: $msg"
      case EbcError.ParseError(msg)    => s"${RED}Parse Error: $msg"
      case EbcError.RuntimeError(msg)  => s"${RED}Runtime Error: $msg"
      case EbcError.DataLoadError(msg) => s"${RED}Data Load Error: $msg"

  private def errorMessage(error: EbcError): String =
    error match
      case EbcError.Unsolved(msg)      => msg
      case EbcError.ParseError(msg)    => msg
      case EbcError.RuntimeError(msg)  => msg
      case EbcError.DataLoadError(msg) => msg

  private def formatStatusMark(parts: PartRun*): String =
    val (mark, color) = aggregateStatus(parts.map(_.status))
    s"[$color$mark$RESET]"

  private def aggregateStatus(statuses: Seq[PartStatus]): (String, String) =
    if statuses.exists(isFailedStatus) then ("X", RED)
    else if statuses.exists(isUnknownStatus) then ("?", MAGENTA)
    else if statuses.nonEmpty && statuses.forall(_ == PartStatus.Passed) then ("V", GREEN)
    else ("?", MAGENTA)

  private def isPassed(result: PartTestResult): Boolean =
    result.run.status == PartStatus.Passed

  private def isFailed(result: PartTestResult): Boolean =
    isFailedStatus(result.run.status)

  private def isUnknown(result: PartTestResult): Boolean =
    isUnknownStatus(result.run.status)

  private def isFailedStatus(status: PartStatus): Boolean =
    status == PartStatus.Failed || status == PartStatus.Error

  private def isUnknownStatus(status: PartStatus): Boolean =
    status == PartStatus.Unverified || status == PartStatus.Unsolved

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
