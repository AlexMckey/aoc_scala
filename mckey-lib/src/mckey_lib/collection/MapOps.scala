package mckey_lib.collection

object MapOps:
  extension [A, B](self: Map[A, B])
    def swap: Option[Map[B, A]] =
      val swapped = self.map { case (k, v) => v -> k }
      Option.when(swapped.size == self.size)(swapped)
    def mapAt(a: A)(f: B => B): Map[A, B] = self.updatedWith(a):
      case None    => None
      case Some(b) => Some(f(b))

    def plusAt(a: A, b: B)(using N: Numeric[B]): Map[A, B] = self.updatedWith(a):
      case None     => Some(b)
      case Some(b2) => Some(N.plus(b2, b))

    def union[C](a: A, c: C)(using S: B =:= Set[C]): Map[A, B] = self.updatedWith(a):
      case None    => Some(S.flip(Set(c)))
      case Some(b) => Some(S.flip(S(b) + c))

    def minus[C](a: A, c: C)(using S: B =:= Set[C]): Map[A, B] =
      val newSet = self.get(a).fold(Set.empty)(_ - c)
      if newSet.isEmpty then
        self - a
      else
        self + (a -> S.flip(newSet))

    def append[C](a: A, c: C)(using V: B =:= Vector[C]): Map[A, B] = self.updatedWith(a):
      case None    => Some(V.flip(Vector(c)))
      case Some(b) => Some(V.flip(V(b) :+ c))
