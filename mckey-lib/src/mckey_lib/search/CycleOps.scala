package mckey_lib.search

import scala.math.Numeric.Implicits.given
import scala.annotation.tailrec

object CycleOps:
  /*
   * Returns (number of elements before cycle starts, period of cycle)
   *
   * numReps indicates the number of times the cycle must repeat in order to be
   * considered a cycle. When numReps = 0 it will detect the first repeated
   * element, without needing the elements between to repeat.
   *
   * The predicate allows specifying that the cycle must start with an element
   * that meets specific criteria.
  */
  def detectCycle[A](it: Iterator[A], numReps: Int = 4, p: A => Boolean = (_: A) => true): Option[(Int, Int)] =
    require(numReps >= 0, s"Cycle repetition count must be non-negative, got $numReps")
    def hasReps(list: LazyList[A], index: Int)(start: (Int, LazyList[A])): Boolean =
      val (startIndex, startList) = start
      val size = (index - startIndex) * numReps
      list.take(size) == startList.take(size)

    @tailrec
    def naiveDetectCycle(list: LazyList[A], seen: Map[A, Vector[(Int, LazyList[A])]], index: Int): Option[(Int, Int)] =
      if list.isEmpty then
        None
      else
        val element = list.head
        val result = for
          starts <- seen.get(element)
          if p(element)
          start <- starts.find(hasReps(list, index))
          startIndex = start._1
        yield (startIndex, index - startIndex)
        result match
          case Some(answer) => Some(answer)
          case None => naiveDetectCycle(list.tail,
            seen + (element -> seen.getOrElse(element, Vector.empty).appended((index, list))),
            index + 1
          )

    naiveDetectCycle(LazyList.from(it), Map.empty, 0)
  end detectCycle

  /* Given the number of iterations before a cycle starts, the length of the cycle,
   * as returned by detectCycle, and the huge target you want to hit, return the
   * smaller equivalent number of iterations.
   */
  def cycledEquivalentIterations(start: Long, cycle: Long, target: Long): Long =
    (target - start) % cycle + start

  /* Given the number of iterations before a cycle starts, the length of the cycle,
   * as returned by detectCycle, the huge target you want to hit, and a function
   * that returns the value after the given number of iterations, return the
   * smaller value after the huge target of iterations.
   *
   * Use this when the cycle is increasing by a constant every period. Just drop
   * cycledEquivalentIterations if the cycle repeats exactly every
   * period. (i.e. if you didn't do some sort of mapping on detectCycle
   * that you won't apply here.)
   */
  def cycledEquivalentValue(start: Long, cycle: Long, target: Long, f: Long => Long): Long =
    val valueAtStart = f(start)
    val valueAtEquivalent = f(cycledEquivalentIterations(start, cycle, target))
    val increaseAtEquivalent = valueAtEquivalent - valueAtStart
    val valueAtEnd = f(start + cycle)
    val numberOfPeriods = (target - start) / cycle
    val increasePerPeriod = valueAtEnd - valueAtStart
    valueAtStart + numberOfPeriods * increasePerPeriod + increaseAtEquivalent

  /** Floyd's tortoise-and-hare cycle detection on an eventually cyclic function `f`.
    *
    * Requires repeated application of `f` from `start` to enter a cycle; it
    * does not terminate for a non-cyclic infinite sequence.
    *
    * @return `(mu, lambda)` — start index of the cycle and its period
    */
  def floyd[A](start: A, f: A => A)(using CanEqual[A, A]): (Int, Int) =
    var tortoise = f(start)
    var hare = f(f(start))
    while tortoise != hare do
      tortoise = f(tortoise)
      hare = f(f(hare))

    var mu = 0
    tortoise = start
    while tortoise != hare do
      tortoise = f(tortoise)
      hare = f(hare)
      mu += 1

    var lambda = 1
    hare = f(tortoise)
    while tortoise != hare do
      hare = f(hare)
      lambda += 1

    (mu, lambda)

  /** Brent's cycle detection — usually fewer `f` calls than Floyd.
    *
    * Requires repeated application of `f` from `start` to enter a cycle; it
    * does not terminate for a non-cyclic infinite sequence.
    *
    * @return `(mu, lambda)` — start index of the cycle and its period
    */
  def brent[A](start: A, f: A => A)(using CanEqual[A, A]): (Int, Int) =
    var power = 1
    var lambda = 1
    var tortoise = start
    var hare = f(start)

    while tortoise != hare do
      if power == lambda then
        tortoise = hare
        power *= 2
        lambda = 0
      hare = f(hare)
      lambda += 1

    tortoise = start
    hare = start
    var i = 0
    while i < lambda do
      hare = f(hare)
      i += 1

    var mu = 0
    while tortoise != hare do
      tortoise = f(tortoise)
      hare = f(hare)
      mu += 1

    (mu, lambda)
