# `mckey_lib.traverse`

Обходы и поиск пути: BFS, DFS, Dijkstra, A*, восстановление путей и топологическая сортировка.

## Recommended API (default path)

| Need | Use |
|------|-----|
| Unweighted distance / path | `BFS(start, neighbors)` |
| Flood fill / components | `BFS.floodFill`, `BFS.components`, multi-source `BFS.distancesFrom` |
| Weighted Int costs | `Dijkstra(start, neighborsWithCost)` |
| Weighted Long costs | `Dijkstra.long(start, neighbors).distanceTo(target)` → bridges to `PriorityQueue` |
| Heuristic goal | `AStar(start, neighbors)(heuristic).search(target)` or `search(goal)`. Unit costs: `AStar.uniform` |
| Some path / all simple paths | `DFS` / `DFS.findAllPaths` (depth ≠ shortest distance) |
| Dependency order | `TSort` |

### Path results

`findPath` / `findPathWithCost` return `Option[...]`:

- `Some(path)` including `Some(List(start))` when start matches the goal
- `None` when unreachable

## Advanced escape hatch

`mckey_lib.queue.PriorityQueue` / `Queue.unfold` — generic costs, custom dedup keys,
`Either[next, done]` step style. Prefer when the `PathSearch` surface is not enough.

Do **not** invent a fourth search stack. New features land on `BFS`/`Dijkstra` first.
