# `mckey_lib.geometry`

Общие геометрические типы, в первую очередь результат пересечения: точка, пересекающийся отрезок или отсутствие пересечения.

## Integer grid (`geometry.grid`) — operator cheat-sheet

| Op / method | Meaning |
|---|---|
| `p + q`, `p - q`, `p * k` | Vector arithmetic |
| `p + d`, `p ~ d` | Step by `Dir` |
| `p ~~ d` | Infinite ray as iterator |
| `p \|-\| q` | Manhattan distance |
| `p.chebyshevDistance(q)` | Chebyshev / king-move distance |
| `p >=< size` | Half-open bounds `0 <= x < w, 0 <= y < h` |
| `p >=< box` | Inclusive box containment |
| `p %% size`, `p %% grid` | Positive wrap (torus) |
| `p +-> q` | Manhattan axis steps as `Dir`s |
| `p.rotL` / `rotR` | 90° turns, **y-down** (AoC default) |
| `p.rotLMath` / `rotRMath` | 90° turns, **y-up** (Cartesian) |

Import day code with:

```scala
import mckey_lib.grids.*
import mckey_lib.grids.given
```
