package aoc_lib.aoc_sol

import aoc_lib.parser.Parser

// Type aliases для базовых типов
type Year = Int
type Day = Int

// Тип результата
type Result = Int | Long | BigInt | String

// Идентификатор для Solution-а
case class SolId(year: Year, day: Day, title: String = "", altId: String = "")

// Enum для различных типов ошибок AoC
enum AOCError:
  case Unsolved(message: String = "Not implemented yet")
  case ParseError(message: String)
  case RuntimeError(message: String)
  case DataLoadError(message: String)

// Type aliases для результатов
type EResult = Either[AOCError, Result]

given CanEqual[Result, Result] = CanEqual.derived

// Ожидаемый результат
type ExpectedResult = (part1: Option[Result], part2: Option[Result])

val ExpEmpty: ExpectedResult = (None, None)

// Type alias для загрузчика данных
type DataLoader = (Year, Day) => EResult

// Тестовый случай для Solution
case class TestCase private (
  testName: String,
  testInput: String,
  expected: ExpectedResult = (None, None),
  isTestCase: Boolean = true
)

object TestCase:
  def apply(name: String, input: String, exp: ExpectedResult): TestCase = 
    new TestCase(name, input, exp)
  def RealCase(exp: ExpectedResult): TestCase = TestCase("RealCase", "", exp, false)  

// Метрики производительности
case class PerformanceMetrics(executionTime: Long, memoryUsage: Long)
object PerformanceMetrics:
  // Нулевые метрики для тестов
  val zero: PerformanceMetrics = PerformanceMetrics(0L, 0L)

// Основные типы результатов с поддержкой памяти и производительности
case class PartResult(
  part: Int,
  performance: PerformanceMetrics,
  result: EResult,
  expected: Option[Result]
):
  def succeed: Boolean = result match
    case Right(value) => expected.contains(value)
    case _ => false

case class SolutionResult(
  id: SolId,
  parsing: PerformanceMetrics,
  res1: PartResult,
  res2: PartResult,
  isTestCase: Boolean = true
)