# `mckey_lib.aoc_sol`

Инфраструктура Advent of Code: `AoCSol[Input]`, входные данные, тестовые примеры, ожидаемые ответы и запуск.

`parse` возвращает `Parsed[Input]` (`Either[ParseError, Input]`).

```scala
object Day01 extends Year2025Day[List[Int]](1, "Title"):
  def part1(data: List[Int]) = ...

@fmt("{from}-{to}")
case class IdRange(from: Long, to: Long) derives Parse
```

В чистовом дне парсер считает вход валидным. Проверки ошибок — в `.sc`.
