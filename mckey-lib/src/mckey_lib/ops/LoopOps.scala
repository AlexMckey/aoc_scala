package mckey_lib.ops

import scala.annotation.tailrec

object LoopOps:
  extension (n: Int)
    def repeated[A](a: A)(f: A => A): A =
      @tailrec
      def loop(i: Int, acc: A): A =
        if i <= 0 then acc
        else loop(i - 1, f(acc))
  
      loop(n, a)

  // Stack-safe variant that returns a reusable function.
  def repeated[A](f: A => A, n: Int): A => A =
    (a: A) => n.repeated(a)(f)
