import mckey_lib.search.BinarySearch

val binarySearchExamples = {
// Find the smallest square side whose area is at least 200.
val (side, area) =
  BinarySearch.binarySearch(0, 100)(n => n * n)(_ >= 200)

println(s"First side with area >= 200: side=$side, area=$area")

// AoC-style capacity search: the first number of workers that finishes in time.
def minutesNeeded(workers: Long): Long =
  (1000L + workers - 1) / workers

val (workers, minutes) =
  BinarySearch.binarySearch(1L, 1000L)(minutesNeeded)(_ <= 20L)

println(s"Minimum workers: $workers, completion time: $minutes minutes")
}
