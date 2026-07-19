package mckey_lib.queue

import scala.collection.mutable

extension [A](self: mutable.Queue[A])
  /** Destructive iterator that drains the queue. */
  def obliterator: Iterator[A] = new Iterator[A]:
    override def hasNext: Boolean = self.nonEmpty
    override def next(): A = self.dequeue()

extension [A](self: mutable.PriorityQueue[A])
  /** Destructive iterator that drains the priority queue. */
  def obliterator: Iterator[A] = new Iterator[A]:
    override def hasNext: Boolean = self.nonEmpty
    override def next(): A = self.dequeue()

object Queue:
  def unfoldOpt[A, B](initial: A*)(step: A => Either[Iterable[A], B]): Option[B] =
    val queue = mutable.Queue.from(initial)
    var result = Option.empty[B]

    while queue.nonEmpty && result.isEmpty do
      step(queue.dequeue()) match
        case Right(value) => result = Some(value)
        case Left(next)   => queue.enqueueAll(next)

    result

  /** Unsafe convenience method. Throws when the unfold produces no result. */
  def unfold[A, B](initial: A*)(step: A => Either[Iterable[A], B]): B =
    unfoldOpt(initial*)(step).getOrElse:
      throw new NoSuchElementException("Queue.unfold exhausted the queue without producing a result")

  def unfoldPathOpt[A, B](initial: A*)(step: A => Either[Iterable[A], B]): Option[(B, List[A])] =
    val queue = mutable.Queue.from(initial)
    val seen = mutable.Set.from(initial)
    val cameFrom = mutable.Map.empty[A, A]
    var result = Option.empty[(B, List[A])]

    while queue.nonEmpty && result.isEmpty do
      val current = queue.dequeue()
      step(current) match
        case Right(value) =>
          val path = mutable.ListBuffer[A](current)
          var node = current
          while cameFrom.contains(node) do
            node = cameFrom(node)
            path += node
          result = Some(value -> path.reverse.toList)

        case Left(next) =>
          for node <- next do
            if seen.add(node) then
              cameFrom(node) = current
              queue.enqueue(node)

    result

  /** Unsafe convenience method. Throws when the unfold produces no result. */
  def unfoldPath[A, B](initial: A*)(step: A => Either[Iterable[A], B]): (B, List[A]) =
    unfoldPathOpt(initial*)(step).getOrElse:
      throw new NoSuchElementException("Queue.unfoldPath exhausted the queue without producing a result")

  def unfoldU[A](initial: A)(next: A => Iterable[A]): Unit =
    val queue = mutable.Queue(initial)
    while queue.nonEmpty do
      queue.enqueueAll(next(queue.dequeue()))

trait Priority[A, D, C]:
  def costNumeric: Numeric[C]
  def costOrdering: Ordering[C]
  def dedup(value: A): Option[D]

object Priority:
  def least[A, C: {Numeric, Ordering}, D](key: A => D): Priority[A, D, C] =
    new Priority[A, D, C]:
      override val costNumeric: Numeric[C] = summon[Numeric[C]]
      override val costOrdering: Ordering[C] = summon[Ordering[C]]
      override def dedup(value: A): Option[D] = Some(key(value))

object PriorityQueue:
  private final case class Entry[A, C](node: A, totalCost: C)

  private def addCost[A, D, C](current: C, edge: C)(using priority: Priority[A, D, C]): Option[C] =
    val numeric = priority.costNumeric
    val ordering = priority.costOrdering
    require(
      !ordering.lt(edge, numeric.zero),
      s"PriorityQueue.dijkstra requires non-negative edge costs, got $edge"
    )

    (current, edge) match
      case (left: Int, right: Int) =>
        val candidate = left.toLong + right
        Option.when(candidate <= Int.MaxValue)(candidate.toInt.asInstanceOf[C])
      case (left: Long, right: Long) =>
        Option.when(left <= Long.MaxValue - right)((left + right).asInstanceOf[C])
      case _ =>
        Some(numeric.plus(current, edge))

  /**
   * Dijkstra-style search returning both the produced value and its minimum total cost.
   *
   * Edge costs must be non-negative. Paths with overflowing `Int` or `Long` costs are skipped.
   */
  def dijkstraOpt[A, B, D, C](start: A)
                             (using priority: Priority[A, D, C])
                             (step: A => Either[Iterable[(A, C)], B]): Option[(B, C)] =
    val numeric = priority.costNumeric

    given Ordering[Entry[A, C]] with
      override def compare(left: Entry[A, C], right: Entry[A, C]): Int =
        priority.costOrdering.compare(right.totalCost, left.totalCost)

    val queue = mutable.PriorityQueue(Entry(start, numeric.zero))
    val bestCost = mutable.Map.empty[D, C]
    priority.dedup(start).foreach(bestCost(_) = numeric.zero)
    var result = Option.empty[(B, C)]

    while queue.nonEmpty && result.isEmpty do
      val entry = queue.dequeue()
      val isCurrent =
        priority.dedup(entry.node).forall: key =>
          bestCost.get(key).contains(entry.totalCost)

      if isCurrent then
        step(entry.node) match
          case Right(value) => result = Some(value -> entry.totalCost)
          case Left(edges) =>
            for (nextNode, edgeCost) <- edges do
              addCost(entry.totalCost, edgeCost).foreach: candidate =>
                priority.dedup(nextNode) match
                  case Some(key) =>
                    if bestCost.get(key).forall(priority.costOrdering.lt(candidate, _)) then
                      bestCost(key) = candidate
                      queue.enqueue(Entry(nextNode, candidate))
                  case None =>
                    queue.enqueue(Entry(nextNode, candidate))

    result

  /** Unsafe convenience method. Throws when the search produces no result. */
  def dijkstra[A, B, D, C](start: A)
                          (using priority: Priority[A, D, C])
                          (step: A => Either[Iterable[(A, C)], B]): (B, C) =
    dijkstraOpt(start)(step).getOrElse:
      throw new NoSuchElementException("PriorityQueue.dijkstra exhausted the queue without producing a result")

  def unfoldOpt[A, B, D, C](start: A)
                            (using priority: Priority[A, D, C])
                            (step: A => Either[Iterable[(A, C)], B]): Option[B] =
    dijkstraOpt(start)(step).map(_._1)

  /** Unsafe convenience method. Throws when the unfold produces no result. */
  def unfold[A, B, D, C](start: A)
                         (using priority: Priority[A, D, C])
                        (step: A => Either[Iterable[(A, C)], B]): B =
    unfoldOpt(start)(step).getOrElse:
      throw new NoSuchElementException("PriorityQueue.unfold exhausted the queue without producing a result")

  def unfoldU[A: Ordering](initial: IterableOnce[A])(next: A => Iterable[A]): Unit =
    val queue = mutable.PriorityQueue.from(initial)
    while queue.nonEmpty do
      queue ++= next(queue.dequeue())
