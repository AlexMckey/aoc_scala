import mckey_lib.ops.StringOps.slicesFrom
import mckey_lib.parser.Parser

import scala.annotation.tailrec

val sample =
  """123 328  51 64
    | 45 64  387 23
    |  6 98  215 314
    |*   +   *   +  """.stripMargin

val lines = Parser.lines[String].parse(sample).toOption.get
val numberRows = lines.init
val operationRow = lines.last
val operations = operationRow.filterNot(_.isWhitespace)

def calculate(operation: Char, numbers: Iterable[Long]): Long =
  operation match
    case '+' => numbers.sum
    case '*' => numbers.product

def solve(problems: Seq[(Char, Iterable[Long])]): Long =
  problems.map(calculate).sum

val horizontalNumbers =
  numberRows.map(_.trim.split("\\s+").map(_.toLong).toList).transpose

val part1 =
  solve(operations.zip(horizontalNumbers))

@tailrec
def chunks(columns: List[String], acc: List[List[Long]] = Nil): List[List[Long]] =
  columns match
    case Nil => acc.reverse
    case _ =>
      val (numbers, rest) = columns.span(_.nonEmpty)
      chunks(rest.drop(1), numbers.map(_.toLong) :: acc)

val width = numberRows.map(_.length).max
val alignedRows =
  if numberRows.forall(_.length == width) then numberRows
  else numberRows.map(_.padTo(width, ' '))
val columns = alignedRows.transpose.map(_.mkString.trim)

val part2 =
  solve(operations.zip(chunks(columns)))

val starts =
  operationRow.indices.filter(i => operationRow(i) == '+' || operationRow(i) == '*').toVector
val problemWidth = lines.map(_.length).max
val problemRows =
  numberRows
    .map(_.padTo(problemWidth, ' ').slicesFrom(starts))
    .transpose

val alternativePart1 =
  solve(operations.zip(problemRows.map(_.map(_.trim.toLong))))

val alternativePart2 =
  solve:
    operations.zip:
      problemRows.map:
        _.transpose
          .map(_.mkString.trim)
          .filter(_.nonEmpty)
          .map(_.toLong)

assert(part1 == 4277556L)
assert(part2 == 3263827L)
assert(alternativePart1 == part1)
assert(alternativePart2 == part2)
