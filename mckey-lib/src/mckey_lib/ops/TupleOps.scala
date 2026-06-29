package mckey_lib.ops

import mckey_lib.{Pair, Triple}

object TupleOps:

  // Pair- and Triple-specific operations
  extension [A, B](self: (A, B))
    inline def fold[C](f: (A, B) => C): C                  = f(self._1, self._2)
    inline def lmap[C](fa: A => C): (C, B)                 = (fa(self(0)), self(1))
    inline def rmap[C](fb: B => C): (A, C)                 = (self(0), fb(self(1)))
    inline def bimap[C, D](fa: A => C, fb: B => D): (C, D) = (fa(self(0)), fb(self(1)))

  extension [A, B, C](self: (A, B, C))
    inline def fold[D](f: (A, B, C) => D): D = f(self._1, self._2, self._3)

  extension [A](self: Pair[A])
    def difference(using N: Numeric[A]): A = N.minus(self._2, self._1)

  extension [A](self: Triple[A])
    inline def set(i: 0 | 1 | 2, a: A): Triple[A] =
      if i == 0 then (a, self(1), self(2))
      else if i == 1 then (self(0), a, self(2))
      else (self(0), self(1), a)
    inline def get(i: 0 | 1 | 2): A = self(i).asInstanceOf[A]

  // Homogeneous tuples
  extension [T <: NonEmptyTuple, A](self: T)(using ev: Tuple.Union[T] =:= A)
    inline def map1[B](f: A => B): Tuple.Map[T, [X] =>> B] =
      self.map[[X] =>> B]([X] => (x: X) => f(x.asInstanceOf[A]))
        .asInstanceOf[Tuple.Map[T, [X] =>> B]]

    inline def fold1[R](f: List[A] => R): R =
      f(self.toList.asInstanceOf[List[A]])

    inline def foldLeft[B](z: B)(op: (B, A) => B): B =
      self.toList.asInstanceOf[List[A]].foldLeft(z)(op)

    inline def reduce(op: (A, A) => A): A =
      self.toList.asInstanceOf[List[A]].reduce(op)

    def sum(using N: Numeric[A]): A =
      self.toList.foldLeft(N.zero)((acc, x) => N.plus(acc, x.asInstanceOf[A]))

    def product(using N: Numeric[A]): A =
      self.toList.foldLeft(N.one)((acc, x) => N.times(acc, x.asInstanceOf[A]))

  // Heterogeneous tuples
  extension [T <: Tuple](self: T)
    inline def fold[R](f: T => R): R = f(self)

  extension [T <: Tuple](self: T)
    def toSet: Set[Tuple.Union[T]] =
      self.productIterator.toSet.asInstanceOf[Set[Tuple.Union[T]]]
