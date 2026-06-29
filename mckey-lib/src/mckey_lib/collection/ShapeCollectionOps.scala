package mckey_lib.collection

import scala.collection.IterableOps as ScalaIterableOps

extension [A, CC[_], C](self: C & ScalaIterableOps[A, CC, C])

  def takeTo(p: A => Boolean): C =
    val index = self.iterator.indexWhere(p)
    if index < 0 then self else self.take(index + 1)

  def takeUntil(p: A => Boolean): C =
    self.takeWhile(a => !p(a))

  def fproduct[B](f: A => B): CC[(A, B)] =
    self.map(a => (a, f(a)))

  def strengthL[B](b: B): CC[(B, A)] =
    self.map(b -> _)

  def strengthR[B](b: B): CC[(A, B)] =
    self.map(_ -> b)

  def as[B](b: => B): CC[B] =
    self.map(_ => b)
