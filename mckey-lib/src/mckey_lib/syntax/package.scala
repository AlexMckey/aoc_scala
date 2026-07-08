package mckey_lib

import scala.annotation.targetName

package object syntax:
  export mckey_lib.collection.{
    as,
    asChars,
    asPairs,
    collectToMap,
    collectToMultimap,
    collectToSet,
    countA,
    findFirst,
    findMap,
    findMapOpt,
    foldCollect,
    fornone,
    fproduct,
    lcm,
    mapTo,
    mapToMap,
    maxMap,
    minCollect,
    minMap,
    productMap,
    rangeMap,
    strengthL,
    strengthR,
    sumCollect,
    sumMap,
    sumToMap,
    takeTo,
    takeUntil,
    toBag,
    toMultimap
  }
  export mckey_lib.collection.IterableOps.*
  export mckey_lib.collection.IteratorOps.*
  export mckey_lib.collection.MapOps.*
  export mckey_lib.collection.VectorOps.*
  export mckey_lib.ops.BooleanOps.*
  export mckey_lib.ops.DoubleOps.*
  export mckey_lib.ops.EitherOps.*
  export mckey_lib.ops.IntOps.*
  export mckey_lib.ops.IntegralOps.*
  export mckey_lib.ops.LongOps.*
  export mckey_lib.ops.LoopOps.*
  export mckey_lib.ops.OptionOps.*
  export mckey_lib.ops.StringOps.*
  export mckey_lib.ops.TupleOps.*

  extension [A](a: A)
    inline def pipe[B](inline f: A => B): B = f(a)
    @targetName("pipe")
    inline def |>[B](inline f: A => B): B = f(a)
