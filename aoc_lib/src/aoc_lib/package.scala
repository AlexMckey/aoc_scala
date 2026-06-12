import scala.annotation.targetName

package object aoc_lib:

  extension [A](a: A)
    inline def pipe[B](inline f: A => B): B = f(a)
    @targetName("pipe")
    inline def |>[B](inline f: A => B): B = f(a)
