package aoc_lib.aoc_sol

import aoc_lib.parser.{Parsed, Parser, toEResult}
import aoc_lib.common.timeAndMemory
import aoc_lib.aoc_sol.Output.{printError, printReal, printTest}

import scala.Console.*

// Базовый trait для решения задач AoC
abstract class AoCSol[Input](using val parser: Parser[Input]):
  // Идентификатор решения (должен быть определён в наследниках)
  val id: SolId

  // Основные методы для переопределения
  def parse(input: String): Parsed[Input] = parser.parse(input)
  def part1(data: Input): EResult = Left(AOCError.Unsolved())
  def part2(data: Input): EResult = Left(AOCError.Unsolved())
  
  // Кастомные тестовые данные
  val Tests: List[TestCase] = List.empty
  
  // Ожидаемые результаты
  val Expected: ExpectedResult = (None, None)
  
  // Основной метод запуска (должен быть реализован в mixins)
  // Выполнение решения с измерением производительности
  def run(input: String): SolutionResult =
    val (parsedData, parseTime, parseMemory) = timeAndMemory(parse(input).toEResult)
    val (part1Result, part1Time, part1Memory) = timeAndMemory(parsedData.flatMap(part1))
    val (part2Result, part2Time, part2Memory) = timeAndMemory(parsedData.flatMap(part2))

    SolutionResult(
      id = id,
      parsing = PerformanceMetrics(parseTime, parseMemory),
      res1 = PartResult(1, PerformanceMetrics(part1Time, part1Memory), part1Result, Expected.part1),
      res2 = PartResult(2, PerformanceMetrics(part2Time, part2Memory), part2Result, Expected.part2)
    )
  
  // Основной метод тестирования (должен быть реализован в mixins)
  def test(): List[SolutionResult] =
    Tests.map: testCase =>
      val parsedData = parse(testCase.testInput).toEResult
      val part1Result = parsedData.flatMap(part1)
      val part2Result = parsedData.flatMap(part2)

      SolutionResult(
        id = id.copy(title = s"${id.title} - ${testCase.testName}"),
        parsing = PerformanceMetrics.zero,
        res1 = PartResult(1, PerformanceMetrics.zero, part1Result, testCase.expected.part1),
        res2 = PartResult(2, PerformanceMetrics.zero, part2Result, testCase.expected.part2)
      )
  
  // Унифицированный метод запуска для standalone использования
  def runStandalone(using config: Config = defaultConfig): Unit =
    val RealDataHeader = "\n=== Running on Real Data ==="
    printTest(test())
    println(RealDataHeader)

    RunSupport.loadRealInput(this, config)
      .flatMap(input => RunSupport.runReal(this, input))
      .fold(printError, printReal)
