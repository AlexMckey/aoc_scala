package aoc_lib

type Grid                 = Vector[String]
type Pair[A]              = (A, A)
type Triple[A]            = (A, A, A)
type Neighbors[A]         = A => Iterable[A]
type NeighborsWithCost[A] = A => Iterable[(A, Int)]

//object number:
//  class Extrema[A](val min: A, val max: A)
//
//  given Extrema[Long] = new Extrema(Long.MinValue, Long.MaxValue)
//  given Extrema[Int]  = new Extrema(Int.MinValue, Int.MaxValue)
