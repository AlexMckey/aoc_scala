package mckey_lib.collection

import scala.collection.IterableOnce

extension [A](self: IterableOnce[A])

  def countA(a: A): Int = self.iterator.count(_ == a)

  def fornone(p: A => Boolean): Boolean = self.iterator.forall(a => !p(a))

  def findFirst(p: A => Boolean): A = self.iterator.find(p).get

  def findMap[B](f: A => Option[B]): B = self.iterator.flatMap(f).next()

  def findMapOpt[B](f: A => Option[B]): Option[B] = self.iterator.flatMap(f).nextOption()
