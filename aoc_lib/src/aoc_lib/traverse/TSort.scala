package aoc_lib.traverse

import scala.collection.mutable
import scala.util.boundary

object TSort:

  /** Выполняет топологическую сортировку графа зависимостей.
   * Гарантированно ловит циклы и возвращает ошибку Left.
   */
  def apply[A](nodes: Iterable[A], graph: Map[A, Iterable[A]]): Either[String, List[A]] =
    val visited  = mutable.Set.empty[A]
    val visiting = mutable.Set.empty[A] // Для детекции циклов (серый цвет)
    val result   = mutable.ListBuffer.empty[A]

    // Используем boundary из Scala 3 для безопасного выхода при обнаружении цикла
    boundary:
      def visit(node: A): Unit =
        if visiting.contains(node) then
          boundary.break(Left(s"Обнаружен цикл в графе на элементе: $node"))

        if !visited.contains(node) then
          visiting.add(node)
          val dependencies = graph.getOrElse(node, Nil)
          for dep <- dependencies do
            visit(dep)

          visiting.remove(node)
          visited.add(node)
          result.prepend(node) // Добавляем в начало, чтобы не делать reverse
      end visit

      for node <- nodes do
        visit(node)

      Right(result.toList)

end TSort
