# `mckey_lib.search`

Двоичный поиск порога монотонного предиката и поиск повторяющихся циклов в последовательностях.

## Binary search methods

| Method | Role |
|---|---|
| `binarySearch(lo, hi)(f)(p)` | Alias of `binarySearchFirstTrue` |
| `binarySearchFirstTrue(lo, hi)(f)(p)` | First `n` with `p(f(n))`; requires `!p(f(lo))` and `p(f(hi))` |
| `binarySearchLastFalse(lo, hi)(f)(p)` | Last `n` with `!p(f(n))` under the same invariants |
| `expandBound(start)(f)(p)` | Exponential upper bound until `p` becomes true |
| `binarySearchUnbounded(start)(f)(p)` | `expandBound` + `binarySearchFirstTrue` |

## Cycle detection

| Method | Role |
|---|---|
| `detectCycle(iterator, numReps)` | General sequence cycle with optional start predicate |
| `floyd(start, f)` | Tortoise/hare on `A => A` — O(1) memory |
| `brent(start, f)` | Often fewer `f` evaluations than Floyd |
