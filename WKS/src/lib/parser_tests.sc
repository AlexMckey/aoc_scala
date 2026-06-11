import aoc_lib.parser.Parser
import Parser.{*, given}

// ============================================================================
// ПРИМЕРЫ И ТЕСТЫ ДЛЯ WORKSHEET
// ============================================================================

println("=== ТЕСТ 1: Базовый asRecord для Кортежей ===")
val simpleTupleParser = Parser.asRecord[(Int, Char, String)](" ")
println(simpleTupleParser.parse("-5 F sst")) // Right((-5,F,sst))
println(simpleTupleParser.parse("-5  F  sst")) // Разные пробелы игнорируются -> Right((-5,F,sst))
println(simpleTupleParser.parse("-5 FF sst")) // Ошибка типа -> Error at _2: 'FF' is not Char


println("\n=== ТЕСТ 2: Пылесосы ints и longs для грязных строк ===")
val coordinateInput = "Sensor at x=2345, y=-104443: closest beacon is at x=15, y=0"
println(Parser.ints.parse(coordinateInput))  // Right(List(2345, -104443, 15, 0))
println(Parser.longs.parse(coordinateInput)) // Right(List(2345, -104443, 15, 0))


println("\n=== ТЕСТ 3: Парсинг 2023 Day 5 (If You Give A Seed A Fertilizer) ===")
// Наша сложная структура данных
case class MapRecord(destFrom: Long, sourceFrom: Long, len: Long)
case class DecodeMap(from: String, to: String, maps: List[MapRecord])
type Day5Input = (List[Long], List[DecodeMap])

// Описываем схему через краткие given-цепочки
given rls: Parser[List[Long]]        = Parser.longs // "семена" выковыриваем числовым пылесосом
given rmr: Parser[MapRecord]         = Parser.asRecord[MapRecord](" ")
given rss: Parser[List[MapRecord]]   = Parser.lines[MapRecord]
given rdm: Parser[DecodeMap]         = Parser.fromRegex("""(?s)(.+)-to-(.+) map:\n(.+)""".r)
given rldm: Parser[List[DecodeMap]]  = Parser.blocks[DecodeMap]
given ri: Parser[Day5Input]          = Parser.fromRegex[Day5Input]("""(?s)seeds: ([^\n]+)\n\n(.+)""".r)

val day5Data = "seeds: 79 14 55 13\n\nseed-to-soil map:\n50 98 2\n52 50 48\n\nsoil-to-fertilizer map:\n0 15 37\n37 52 2"

summon[Parser[Day5Input]].parse(day5Data) match {
  case Right((seeds, maps)) =>
    println(s"Успешно распарсен Day 5!")
    println(s"Семена: $seeds")
    println(s"Всего карт: ${maps.size}, первая: ${maps.head}")
  case Left(err) => println(err)
}


println("\n=== ТЕСТ 4: Грязные данные, логи и ветвление орфографии (Комбинаторы `or` и `fromRegex`) ===")
// Типичная задача AoC: парсинг логов безопасности или инструкций реактора, где строки имеют разную структуру
// Паттерн 1: "toggle x=10, y=20"
// Паттерн 2: "turn on x=5..12, y=9..10"
case class ToggleCmd(x: Int, y: Int)
case class TurnOnCmd(xStart: Int, xEnd: Int, yStart: Int, yEnd: Int)

enum ReactorCommand:
  case Tgl(c: ToggleCmd)
  case On(c: TurnOnCmd)

// Создаем парсеры для каждого типа инструкций
val toggleParser = Parser.fromRegex[ToggleCmd]("""toggle x=(\d+), y=(\d+)""".r).map(ReactorCommand.Tgl.apply)
val turnOnParser = Parser.fromRegex[TurnOnCmd]("""turn on x=(\d+)\.\.(\d+), y=(\d+)\.\.(\d+)""".r).map(ReactorCommand.On.apply)

// Объединяем их через `or`
given reactorParser: Parser[ReactorCommand] = toggleParser or turnOnParser
val batchParser = Parser.lines[ReactorCommand]

val logData =
  """toggle x=10, y=20
    |turn on x=5..12, y=9..10
    |toggle x=100, y=50""".stripMargin

batchParser.parse(logData) match {
  case Right(commands) => println(s"Считано команд реактора: $commands")
  case Left(err) => println(err)
}


println("\n=== ТЕСТ 5: Глубокая трассировка скрытых ошибок ===")
// Давайте скормим Day 5 битые данные (буква 'X' вместо числа во втором блоке на первой строчке)
val badDay5Data = "seeds: 79 14 55 13\n\nseed-to-soil map:\n50 98 2\n52 50 48\n\nsoil-to-fertilizer map:\nX 15 37\n37 52 2"

summon[Parser[Day5Input]].parse(badDay5Data) match {
  case Right(_)  => println("Ошибка пропущена!")
  case Left(err) => println(s"Автоматический трейс ошибки:\n$err")
  // Ожидаемый вывод: Error at _2.[1].maps.[0].destFrom: 'X' is not Long
  // Читается как: Корневой кортеж элемент_2 (карты) -> [1] (вторая карта) -> maps -> [0] (первая строка) -> destFrom
}
