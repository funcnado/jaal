# Portability & Performance

Jaal is written in **100% pure `.cljc`** with **zero runtime dependencies**, and is continuously tested across **JVM Clojure (JDK 17 & 21)**, **ClojureScript (Node.js)**, and **Babashka**.

## Runtime Notes

### JVM Clojure
Add `io.github.funcnado/jaal` to `deps.edn` (Clojure 1.11+ / 1.12+). All 79 namespaces work out of the box with no native libraries or reflection overhead.

### ClojureScript (Browser & Node.js)
Every namespace compiles cleanly under ClojureScript (including `:advanced` compilation) with zero npm dependencies:

* **No namespace/var shadowing** — internal algorithm modules live under `*.impl.*` so public facades (`jaal.pathfinding`, `jaal.community`, `jaal.flow`, `jaal.connectivity`, `jaal.property`) compile cleanly without JS property collisions.
* **Deterministic PRNG** — `jaal.internal.rng` uses a pure 32-bit Mulberry32 generator so `{:seed 42}` produces the same graphs, mazes, and community partitions in both JS and JVM runtimes.
* **Pure I/O** — `jaal.io.edn` uses `cljs.reader/read-string`, `jaal.io.json` returns plain maps ready for `clj->js` / `js/JSON.stringify`, and renderers (`dot`, `mermaid`, `ascii`) return plain strings.

### Babashka
Add Jaal directly to `bb.edn` `:deps`:

```clojure
{:deps {io.github.funcnado/jaal {:mvn/version "0.3.0"}}}
```

All unit tests run directly on Babashka (`bb test:unit`), making Jaal usable in fast CLI scripts for dependency graph checks, DOT/Mermaid generation, or ASCII maze/grid tools.

### Calling from Java / Kotlin
Because Jaal depends only on `org.clojure/clojure`, any JVM project can invoke it via `clojure.java.api.Clojure`:

```java
IFn require  = Clojure.var("clojure.core", "require");
require.invoke(Clojure.read("jaal.core"));
require.invoke(Clojure.read("jaal.pathfinding"));

Object g = Clojure.var("jaal.core", "directed").invoke();
g = Clojure.var("jaal.core", "add-edge").invoke(g, "a", "b", 4);
g = Clojure.var("jaal.core", "add-edge").invoke(g, "b", "c", 3);

Map<?, ?> path = (Map<?, ?>) Clojure.var("jaal.pathfinding", "dijkstra").invoke(g, "a", "c");
// path.get(Clojure.read(":nodes"))  -> ["a", "b", "c"] (java.util.List)
// path.get(Clojure.read(":weight")) -> 7
```

## Architecture & Complexity Choices

* **Dual-adjacency indexing** — `Graph` maintains both `:out-edges` and `:in-edges`, making `in-degree`, `predecessors`, and `transpose` **O(1)** (which also keeps Kosaraju's SCC and bidirectional Dijkstra fast).
* **Stack-safe iterative algorithms** — DFS, Tarjan's SCC, Kosaraju's SCC, bridges/articulation points, and Hierholzer's Eulerian trail construction are implemented iteratively so deep graphs will not blow the JVM or JS call stack.
* **Portable internal structures** — custom `.cljc` Pairing Heap (`O(1)` insert, `O(log n)` amortized pop-min), persistent FIFO queue, Union-Find Disjoint Set, and HyperLogLog sketches.

## Scaling Guidance

| Bottleneck | Exact Routine | Faster Alternative in Jaal |
| :--- | :--- | :--- |
| Point-to-point shortest path | `pf/dijkstra` | `pf/bidirectional-dijkstra` or `pf/a-star` (with heuristic) |
| Huge state spaces / grids | Materializing `Graph` | `jaal.traversal.implicit`, `pf/implicit-dijkstra`, `pf/implicit-a-star` |
| Diameter on large graphs | `health/diameter` — O(V·(V+E) log V) | `approx/diameter` (multi-sweep lower bound) |
| Betweenness / closeness | `cent/betweenness`, `cent/closeness` | `approx/betweenness`, `approx/closeness`, `approx/harmonic` |
| Reachability counts | `conn/reachability-counts` — O(V²) space | `conn/reachability-counts-estimate` (HyperLogLog, O(V) space) |
| Community detection | `comm/girvan-newman` — O(E²V) | `comm/leiden`, `comm/louvain`, or `comm/label-propagation` |
| Graph isomorphism pre-filter | `tx/isomorphic?` (exact VF2) | `prop/graph-hash` / `prop/wl-isomorphic?` (fast 1-WL check first) |

## Benchmark Baseline (Criterium)

Jaal ships with a reproducible Criterium benchmark suite in `bench/jaal/bench.clj`:

```bash
# Run all benchmarks
clojure -M:bench

# Filter by substring (case-insensitive)
clojure -M:bench dijkstra louvain
```

Representative JVM baseline (`clojure -M:bench`, Criterium quick-benchmark):

| Benchmark | Mean | Std Dev |
| :--- | ---: | ---: |
| `from-edges` (5k V, 20k E) | 5.40 ms | 131.12 µs |
| `bfs` (2k V, 10k E) | 1.00 ms | 22.50 µs |
| `dfs` (2k V, 10k E) | 1.21 ms | 28.86 µs |
| `dijkstra` (2k V, 10k E) | 364.87 µs | 3.56 µs |
| `tarjan-scc` (2k V, 10k E) | 2.51 ms | 44.08 µs |
| `kruskal-mst` (1k V, 8k E) | 6.23 ms | 116.28 µs |
| `prim-mst` (1k V, 8k E) | 2.32 ms | 46.16 µs |
| `dinic-max-flow` (202 V, ~600 E) | 3.47 ms | 40.03 µs |
| `pagerank` (1k V, 8k E, 20 iters) | 7.57 ms | 390.29 µs |
| `louvain` (300 V, 4-block SBM) | 9.28 ms | 164.07 µs |
| `leiden` (300 V, 4-block SBM) | 9.18 ms | 51.15 µs |
| `planar?` true (10×10 grid) | 7.38 ms | 84.43 µs |
| `planar?` false (100 V) | 732.64 µs | 10.78 µs |
| `maze backtracker` (30×30) | 1.11 ms | 35.17 µs |
