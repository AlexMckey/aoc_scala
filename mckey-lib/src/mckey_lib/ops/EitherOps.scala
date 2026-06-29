package mckey_lib.ops

object EitherOps:

  extension (self: Either.type)
    def right[L]: RightProjector[L] = new RightProjector
    def when[L, R](b: Boolean)(ifTrue: => R)(ifFalse: => L): Either[L, R] =
      Either.cond(b, ifTrue, ifFalse)

  class RightProjector[L]:
    def apply[R](r: R): Either[L, R] = Right(r)

  extension [L, R](a: R)
    def toRight: Either[L, R] = Right(a)