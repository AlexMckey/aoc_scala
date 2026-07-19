package mckey_lib.typeclasses

import mckey_lib.{Pair, Triple}

// ============================================================================
// 1. Core typeclass traits
// ============================================================================

trait Semigroup[A]:
  def combine(a0: A, a1: A): A

trait Monoid[A] extends Semigroup[A]:
  def zero: A

trait Functor[F[_]]:
  def map[A, B](fa: F[A])(f: A => B): F[B]

trait Applicative[F[_]] extends Functor[F]:
  def pure[A](a: A): F[A]

  def map2[A, B, C](fa: F[A], fb: F[B])(f: (A, B) => C): F[C]

  override def map[A, B](fa: F[A])(f: A => B): F[B] =
    map2(fa, pure(()))((a, _) => f(a))

trait Traverse[G[_]]:
  def traverse[F[_], A, B](ga: G[A])(f: A => F[B])(using F: Applicative[F]): F[G[B]]

  def sequence[F[_], A](gfa: G[F[A]])(using F: Applicative[F]): F[G[A]] =
    traverse(gfa)(identity)

object Monoid:
  def apply[A](z: A, f: (A, A) => A): Monoid[A] = new Monoid[A]:
    override def zero: A                  = z
    override def combine(a0: A, a1: A): A = f(a0, a1)

// ============================================================================
// 2. Standard monoid implementations
// ============================================================================

// Addition is the default numeric monoid to avoid ambiguous givens.
given IntAddMonoid: [A: Numeric as N] => Monoid[A] =
Monoid(N.zero, N.plus)

// Multiplication is opt-in to avoid ambiguity with the default addition monoid.
object Multiplication:
  given IntMultMonoid: [A: Numeric as N] => Monoid[A] =
    Monoid(N.one, N.times)

/** Merges map values with their semigroup. */
given MapMonoid: [A, B: Semigroup as S] => Monoid[Map[A, B]]:
  def zero: Map[A, B] = Map.empty

  def combine(ab0: Map[A, B], ab1: Map[A, B]): Map[A, B] =
    if (ab0.isEmpty) ab1
    else if (ab1.isEmpty) ab0
    else
      ab1.foldLeft(ab0): (ab, pair) =>
        val (k, v1) = pair
        ab.get(k) match
          case Some(v0) => ab.updated(k, S.combine(v0, v1))
          case None     => ab.updated(k, v1)

given ListMonoid: [A] => Monoid[List[A]] = Monoid(List.empty, _ ++ _)

given SetMonoid: [A] => Monoid[Set[A]] = Monoid(Set.empty, _ ++ _)

given Tuple2Monoid: [A: Monoid as MA, B: Monoid as MB] => Monoid[(A, B)]:
  def zero: (A, B) = (MA.zero, MB.zero)
  def combine(x: (A, B), y: (A, B)): (A, B) =
    val (a1, b1) = x
    val (a2, b2) = y
    (MA.combine(a1, a2), MB.combine(b1, b2))

given OptionApplicative: Applicative[Option] with
  override def pure[A](a: A): Option[A] =
    Some(a)

  override def map2[A, B, C](fa: Option[A], fb: Option[B])(f: (A, B) => C): Option[C] =
    fa.zip(fb).map(f.tupled)

given EitherApplicative[E]: Applicative[[X] =>> Either[E, X]] with
  override def pure[A](a: A): Either[E, A] =
    Right(a)

  override def map2[A, B, C](
                              fa: Either[E, A],
                              fb: Either[E, B]
                            )(f: (A, B) => C): Either[E, C] =
    for
      a <- fa
      b <- fb
    yield f(a, b)

given PairTraverse: Traverse[Pair] with
  override def traverse[F[_], A, B](pair: Pair[A])(f: A => F[B])
                                   (using F: Applicative[F]): F[Pair[B]] =
    F.map2(f(pair._1), f(pair._2))(_ -> _)

given TripleTraverse: Traverse[Triple] with
  override def traverse[F[_], A, B](triple: Triple[A])(f: A => F[B])
                                   (using F: Applicative[F]): F[Triple[B]] =
    F.map2(F.map2(f(triple._1), f(triple._2))(_ -> _), f(triple._3)):
      case ((b1, b2), b3) => (b1, b2, b3)

extension [A](self: Pair[A])
  def traverse[F[_], B](f: A => F[B])(using F: Applicative[F]): F[Pair[B]] =
    summon[Traverse[Pair]].traverse(self)(f)

extension [F[_], A](self: Pair[F[A]])
  def sequence(using F: Applicative[F]): F[Pair[A]] =
    summon[Traverse[Pair]].sequence(self)

extension [A](self: Triple[A])
  def traverse[F[_], B](f: A => F[B])(using F: Applicative[F]): F[Triple[B]] =
    summon[Traverse[Triple]].traverse(self)(f)

extension [F[_], A](self: Triple[F[A]])
  def sequence(using F: Applicative[F]): F[Triple[A]] =
    summon[Traverse[Triple]].sequence(self)

// ============================================================================
// 3. Syntax extensions
// ============================================================================

extension [A: Semigroup as S](self: A)
  // `infix` avoids Scala 3 infix-usage warnings.
  infix def |+|(a: A): A = S.combine(self, a)

// Boolean-controlled monoid helpers
extension (self: Boolean)
  def ??[A](a: => A)(using M: Monoid[A]): A = if self then a else M.zero

// Collection extensions
extension [A](self: Iterable[A])
  /** Folds a collection with its monoid. */
  def suml(using M: Monoid[A]): A = self.foldLeft(M.zero)(M.combine)

  /** Maps elements to a monoid and folds them in one pass. */
  def foldMap[B](f: A => B)(using M: Monoid[B]): B =
    self.foldLeft(M.zero)((b, a) => M.combine(b, f(a)))

