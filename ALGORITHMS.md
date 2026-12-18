# Jaal Algorithm Catalog

Complete catalog of algorithms, data structures, generators, and pure I/O utilities implemented in **Jaal** — a zero-dependency, pure-functional `.cljc` graph and network analysis library for Clojure, ClojureScript, and Babashka, modeled after [YogEx's Algorithm Catalog](https://github.com/code-shoily/yog_ex/blob/main/ALGORITHMS.md).

> **Notation:** $V$ = vertices, $E$ = edges, $k$ = iterations / paths / cliques / samples, $F$ = maximum flow value, $\alpha$ = inverse Ackermann function. All randomized algorithms accept a deterministic `:seed` option via `jaal.internal.rng`.

## Contents

1. [Quick Selection Guide](#quick-selection-guide)
2. [Core Models & Data Structures](#1-core-models--data-structures)
3. [Traversal & Search](#2-traversal--search)
4. [Pathfinding](#3-pathfinding)
5. [Connectivity & Components](#4-connectivity--components)
6. [Spanning Trees & Arborescences](#5-spanning-trees--arborescences)
7. [Network Flow, Cuts & Matching](#6-network-flow-cuts--matching)
8. [Graph Transformations & Operations](#7-graph-transformations--operations)
9. [Graph Properties & Structural Analysis](#8-graph-properties--structural-analysis)
10. [DAG & MultiGraph Algorithms](#9-dag--multigraph-algorithms)
11. [Centrality, Health & Approximation](#10-centrality-health--approximation)
12. [Community Detection & Metrics](#11-community-detection--metrics)
13. [Generators, Grids & Mazes](#12-generators-grids--mazes)
14. [Pure Rendering & I/O](#13-pure-rendering--io)
15. [Scope & Design Boundaries](#scope--design-boundaries)

---

## Quick Selection Guide

### Which Shortest-Path Algorithm?

| Scenario | Recommended Function |
| :--- | :--- |
| Unweighted graph (single pair) | `jaal.pathfinding/shortest-path-unweighted` or `bidirectional-bfs` |
| Unweighted graph (all pairs) | `jaal.pathfinding/all-pairs-unweighted` |
| Non-negative weights (single pair / single source) | `jaal.pathfinding/dijkstra`, `bidirectional-dijkstra`, `single-source-distances` |
| Non-negative weights + admissible heuristic | `jaal.pathfinding/a-star` |
| Negative weights or negative cycle detection | `jaal.pathfinding/bellman-ford`, `negative-cycle?` |
| Directed Acyclic Graph (supports negative weights) | `jaal.dag/shortest-path`, `jaal.dag/longest-path` |
| All-pairs shortest paths (dense / sparse) | `jaal.pathfinding/floyd-warshall` (dense) · `jaal.pathfinding/johnson` (sparse) |
| Top-$k$ alternative loopless paths | `jaal.pathfinding/k-shortest-paths` (Yen's) |
| All tied shortest paths / bounded simple paths | `jaal.pathfinding/all-shortest-paths` · `jaal.pathfinding/all-simple-paths` |
| Two edge-disjoint minimum-cost paths | `jaal.pathfinding/suurballe` |
| Maximum bottleneck / bandwidth path | `jaal.pathfinding/widest-path` |
| Infinite or lazily generated state space | `jaal.pathfinding/implicit-dijkstra`, `implicit-a-star`, `implicit-bellman-ford` |

### Which Flow / Cut / Matching Algorithm?

| Scenario | Recommended Function |
| :--- | :--- |
| General maximum flow | `jaal.flow/dinic` (default `max-flow`) · `edmonds-karp` · `push-relabel` (dense) |
| Minimum-cost flow | `jaal.flow/successive-shortest-path` · `jaal.flow/network-simplex` (large instances) |
| $s$-$t$ minimum cut | `jaal.flow/s-t-min-cut` |
| Global minimum cut (undirected) | `jaal.flow/stoer-wagner` (exact) · `karger-stein` (randomized) |
| All-pairs minimum cuts (undirected) | `jaal.flow/gomory-hu-tree` + `min-cut-query` |
| Bipartite matching (unweighted / weighted) | `jaal.matching/hopcroft-karp` · `jaal.matching/hungarian` |
| General graph maximum matching | `jaal.matching/blossom` |
| Stable matching from preference lists | `jaal.matching/gale-shapley` |

### Which Community Detection Algorithm?

| Scenario | Recommended Function |
| :--- | :--- |
| Fast, high-quality connected communities | `jaal.community/leiden` (or `louvain`) |
| Near-linear speed on large graphs | `jaal.community/label-propagation` |
| Information-theoretic flow communities | `jaal.community/infomap` |
| Full hierarchical dendrogram | `walktrap-hierarchical`, `girvan-newman-hierarchical`, `leiden-hierarchical`, `louvain-hierarchical` |
| Overlapping communities | `jaal.community/clique-percolation` |
| Fixed exact number of $k$ communities | `jaal.community/fluid-communities` |
| Local community around seed nodes | `jaal.community/local-community` |

---

## 1. Core Models & Data Structures

| Structure | Namespace | Complexity | Notes |
| :--- | :--- | :--- | :--- |
| **Dual-Adjacency `Graph`** | `jaal.core`, `jaal.model` | Lookup $O(1)$, `transpose` $O(1)$ | Persistent `:out-edges` + `:in-edges` maps; directed & undirected; `->` threading friendly |
| **Compressed Sparse Row `CSRGraph`** | `jaal.csr` | Edge lookup $O(\log d)$, `transpose` $O(1)$, `common-neighbors` $O(d_u + d_v)$ | Frozen `.cljc` typed-array CSR/CSC model (`from-graph`/`from-edges`/`to-graph`) with zero-repack fast paths across `centrality`, `traversal`, `pathfinding`, `connectivity`, `flow`, and `community` |
| **Acyclicity-Enforced `DAG`** | `jaal.dag` | `to-graph` $O(1)$, `add-edge` $O(V + E)$ | Validates acyclicity on edge insertion; wraps `Graph` |
| **Parallel-Edge `MultiGraph`** | `jaal.multi`, `jaal.multi.model` | Edge lookup $O(1)$, `to-graph` $O(V + E)$ | Edge-ID indexed parallel edges; collapses via `to-graph`, `to-graph-min`, `to-graph-max`, `to-graph-sum` |
| **Disjoint Set (Union-Find)** | `jaal.disjoint-set` | `find` / `union` $O(\alpha(n))$ | Functional Union-Find with path compression & union by rank |
| **Pairing Heap** | `jaal.internal.pairing-heap` | `insert` $O(1)$, `pop-min` $O(\log n)$ amort. | Persistent min-priority queue backing Dijkstra, A*, and Prim |
| **Portable FIFO Queue** | `jaal.internal.queue` | `enqueue` / `dequeue` $O(1)$ | `.cljc` wrapper over `PersistentQueue` / `#queue []` for BFS |
| **HyperLogLog** | `jaal.internal.hll` | `add` / `count` $O(1)$ | Fixed-space cardinality sketch for approximate reachability |
| **Mulberry32 PRNG** | `jaal.internal.rng` | $O(1)$ per draw | Pure, deterministic cross-platform `.cljc` PRNG |

---

## 2. Traversal & Search

| Algorithm | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Breadth-First Search (BFS)** | `jaal.traversal/bfs` | $O(V + E)$ | $O(V)$ | Level-order exploration from a start node |
| **Depth-First Search (DFS)** | `jaal.traversal/dfs` | $O(V + E)$ | $O(V)$ | Iterative stack-safe pre-order / post-order traversal |
| **Stateful Fold Walk** | `jaal.traversal/fold-walk` | $O(V + E)$ | $O(V)$ | Accumulating traversal with `:continue`, `:stop`, and `:halt` control |
| **General / Bounded Walk** | `jaal.traversal/walk`, `walk-until` | $O(V + E)$ | $O(V)$ | Configurable traversal order with optional early stopping predicate |
| **Unweighted Path & Reachability** | `jaal.traversal/find-path`, `reachable?` | $O(V + E)$ | $O(V)$ | Shortest unweighted path reconstruction and reachability check |
| **Best-First Walk** | `jaal.traversal/best-first` | $O((V + E) \log V)$ | $O(V)$ | Priority-queue guided graph exploration |
| **Random Walk** | `jaal.traversal/random-walk` | $O(k)$ | $O(k)$ | Stochastic $k$-step walk with optional deterministic `:seed` |
| **Implicit State-Space Search** | `jaal.traversal.implicit/walk`, `fold-walk`, `walk-until`, `find-path` | $O(V + E)$ | $O(V)$ | On-demand traversal over a `neighbors-fn` without materializing the graph |
| **Kahn's Topological Sort** | `jaal.traversal/topological-sort` | $O(V + E)$ | $O(V)$ | BFS-based topological ordering (`nil` if cyclic) |
| **Lexicographical Topological Sort** | `jaal.traversal/lexicographical-topological-sort` | $O((V + E) \log V)$ | $O(V)$ | Deterministic min-heap topological ordering (supports custom comparator) |

---

## 3. Pathfinding

| Algorithm | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Unweighted Shortest Path** | `jaal.pathfinding/shortest-path-unweighted` | $O(V + E)$ | $O(V)$ | Heap-free BFS returning `{:nodes [...] :weight hop-count}` |
| **All-Pairs Unweighted** | `jaal.pathfinding/all-pairs-unweighted` | $O(V(V + E))$ | $O(V^2)$ | Multi-source BFS distances for all reachable pairs |
| **Dijkstra's Algorithm** | `jaal.pathfinding/dijkstra`, `single-source-distances` | $O((V + E) \log V)$ | $O(V)$ | Single-pair / single-source shortest paths; non-negative weights; custom monoid/comparator `:opts` |
| **A\* Search** | `jaal.pathfinding/a-star` | $O((V + E) \log V)$ | $O(V)$ | Heuristic-guided shortest path for admissible heuristics |
| **Bidirectional BFS** | `jaal.pathfinding/bidirectional-bfs` | $O(V + E)$ | $O(V)$ | Meet-in-the-middle unweighted single-pair shortest path |
| **Bidirectional Dijkstra** | `jaal.pathfinding/bidirectional-dijkstra` | $O((V + E) \log V)$ | $O(V)$ | Meet-in-the-middle weighted shortest path using $O(1)$ `transpose` |
| **Bellman-Ford** | `jaal.pathfinding/bellman-ford`, `negative-cycle?`, `negative-cycle` | $O(V \cdot E)$ | $O(V)$ | Supports negative weights, reachable negative-cycle detection, and negative-cycle witness extraction |
| **Implicit Pathfinding** | `jaal.pathfinding/implicit-dijkstra`, `implicit-a-star`, `implicit-bellman-ford` | $O((V + E) \log V)$ / $O(VE)$ | $O(V)$ | Shortest paths over lazy `(fn [node] [[nbr weight] ...])` state spaces |
| **Floyd-Warshall** | `jaal.pathfinding/floyd-warshall` | $O(V^3)$ | $O(V^2)$ | Dense all-pairs shortest paths (supports negative weights, detects negative cycles) |
| **Johnson's Algorithm** | `jaal.pathfinding/johnson` | $O(V^2 \log V + V E)$ | $O(V^2)$ | Sparse all-pairs shortest paths via Bellman-Ford reweighting + Dijkstra |
| **Distance Matrix (POI)** | `jaal.pathfinding/distance-matrix` | Auto-selected | $O(V^2)$ | Pairwise distances for all nodes or a POI subset (auto-picks Dijkstra vs Floyd-Warshall) |
| **Widest Path (Max Bottleneck)** | `jaal.pathfinding/widest-path` | $O((V + E) \log V)$ | $O(V)$ | Maximizes minimum edge capacity along a path |
| **Yen's $K$-Shortest Paths** | `jaal.pathfinding/k-shortest-paths` | $O(k \cdot V(E + V \log V))$ | $O(k V)$ | Top-$k$ shortest loopless paths between two nodes |
| **All Shortest Paths** | `jaal.pathfinding/all-shortest-paths` | $O((V + E) \log V + P \cdot V)$ | $O(P \cdot V)$ | Enumerates all tied shortest paths via Brandes DAG (optional `:max-paths` and semiring `:opts`) |
| **All Simple Paths** | `jaal.pathfinding/all-simple-paths` | Output-sensitive | $O(V)$ stack | Iterative DFS enumerating loopless paths with optional `:max-depth` and `:max-paths` |
| **Suurballe's Algorithm** | `jaal.pathfinding/suurballe` | $O((V + E) \log V)$ | $O(V)$ | Two edge-disjoint paths of minimum total weight |
| **Brandes SSSP Discovery** | `jaal.pathfinding/brandes-discovery` | $O(V E)$ / $O((V + E) \log V)$ | $O(V + E)$ | Shortest-path DAG & path-count discovery used for Brandes centrality |
| **Tree LCA & Distance** | `jaal.pathfinding/lca-preprocess`, `lca`, `tree-distance` | $O(V \log V)$ prep, $O(\log V)$ query | $O(V \log V)$ | Binary-lifting lowest common ancestor & distance queries on trees |
| **Chinese Postman Problem** | `jaal.pathfinding/chinese-postman` | $O(k(E + V \log V) + k^2 2^k)$ | $O(V + 2^k)$ | Shortest closed tour traversing every edge ($k$ = odd-degree vertices) |
| **Path Utilities** | `jaal.pathfinding.path/*` | $O(V)$ | $O(V)$ | `make-path`, `edges`, `path-length`, `reverse-path`, `reconstruct-nodes`, `hydrate-path` |

---

## 4. Connectivity & Components

| Algorithm | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Connected Components** | `jaal.connectivity/connected-components`, `connected?` | $O(V + E)$ | $O(V)$ | Connected components of undirected graphs |
| **Weakly Connected Components** | `jaal.connectivity/weakly-connected-components` | $O(V + E)$ | $O(V)$ | Components of directed graphs ignoring edge direction |
| **Tarjan's SCC** | `jaal.connectivity/tarjan`, `strongly-connected-components` | $O(V + E)$ | $O(V)$ | Single-pass iterative strongly connected components |
| **Kosaraju's SCC** | `jaal.connectivity/kosaraju` | $O(V + E)$ | $O(V)$ | Two-pass iterative SCC leveraging $O(1)$ `transpose` |
| **SCC Condensation DAG** | `jaal.connectivity/condensation` | $O(V + E)$ | $O(V + E)$ | Collapses each SCC into a vertex of a `jaal.dag/DAG` (`{:dag :node->scc :sccs}`) |
| **Bridges & Articulation Points** | `jaal.connectivity/bridges`, `articulation-points`, `bridges-and-articulation-points` | $O(V + E)$ | $O(V)$ | Tarjan's cut-edge and cut-vertex detection |
| **Biconnected Components & Block-Cut Tree** | `jaal.connectivity/biconnected-components`, `block-cut-tree` | $O(V + E)$ | $O(V + E)$ | Maximal 2-vertex-connected blocks and bipartite block-cut forest |
| **$K$-Core & Shell Decomposition** | `jaal.connectivity/k-core`, `core-numbers`, `degeneracy`, `shell-decomposition` | $O(V + E)$ | $O(V)$ | Linear-time Batagelj-Zaveršnik core numbers, degeneracy, and $k$-shell extraction |
| **Exact Reachability Counts** | `jaal.connectivity/reachability-counts` | $O(V(V + E))$ | $O(V^2)$ | Exact ancestor/descendant counts via SCC condensation + DAG DP |
| **Approximate Reachability (HLL)** | `jaal.connectivity/reachability-counts-estimate` | $O(V + E)$ | $O(V)$ | HyperLogLog sketch-based ancestor/descendant cardinality estimation |

---

## 5. Spanning Trees & Arborescences

| Algorithm | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Kruskal's MST** | `jaal.mst/kruskal` | $O(E \log E)$ | $O(V)$ | Edge-sorting MST backed by `jaal.disjoint-set` |
| **Prim's MST** | `jaal.mst/prim` | $O(E \log V)$ | $O(V)$ | Vertex-growing MST backed by pairing heap |
| **Borůvka's MST** | `jaal.mst/boruvka` | $O(E \log V)$ | $O(V)$ | Component-merging MST |
| **Maximum Spanning Tree** | `jaal.mst/maximum-spanning-tree` | $O(E \log E)$ | $O(V)$ | Maximum total weight spanning tree/forest |
| **Chu-Liu / Edmonds' Arborescence** | `jaal.mst/minimum-arborescence` | $O(V \cdot E)$ | $O(V)$ | Minimum-weight directed spanning arborescence rooted at `root` |
| **Wilson's Algorithm** | `jaal.mst/uniform-spanning-tree` | $O(\text{hit time})$ | $O(V)$ | Uniform random spanning tree via loop-erased random walks |

---

## 6. Network Flow, Cuts & Matching

| Algorithm | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Edmonds-Karp** | `jaal.flow/edmonds-karp` | $O(V E^2)$ | $O(V + E)$ | Max flow via shortest BFS augmenting paths |
| **Dinic's Algorithm** | `jaal.flow/dinic`, `max-flow` | $O(V^2 E)$ | $O(V + E)$ | Max flow via level graphs & blocking flows (default `max-flow`) |
| **Push-Relabel** | `jaal.flow/push-relabel` | $O(V^3)$ | $O(V + E)$ | Preflow-push max flow; strong on dense networks |
| **$s$-$t$ Minimum Cut** | `jaal.flow/s-t-min-cut`, `extract-min-cut` | Same as max flow | $O(V + E)$ | Extracts minimum $s$-$t$ cut partition from residual graph |
| **Successive Shortest Path** | `jaal.flow/successive-shortest-path` | $O(F \cdot E \log V)$ | $O(V + E)$ | Min-cost max-flow via potentials + Dijkstra |
| **Network Simplex** | `jaal.flow/network-simplex` | Near-polynomial (emp.) | $O(V + E)$ | Spanning-tree simplex for large minimum-cost flow instances |
| **Stoer-Wagner** | `jaal.flow/stoer-wagner` | $O(V E \log V)$ | $O(V^2)$ | Deterministic global minimum cut on weighted undirected graphs |
| **Karger-Stein** | `jaal.flow/karger-stein` | $O(V^2 \log^3 V)$ | $O(V + E)$ | Randomized recursive-contraction global min-cut |
| **Gomory-Hu Tree** | `jaal.flow/gomory-hu-tree`, `min-cut-query` | $O(V \cdot \text{MaxFlow})$ | $O(V + E)$ | Gusfield's algorithm encoding all-pairs minimum cuts in a tree |
| **Hopcroft-Karp** | `jaal.matching/hopcroft-karp` | $O(E \sqrt{V})$ | $O(V)$ | Maximum cardinality bipartite matching |
| **Hungarian Algorithm** | `jaal.matching/hungarian` | $O(V^3)$ | $O(V^2)$ | Minimum/maximum weight bipartite assignment |
| **Edmonds' Blossom** | `jaal.matching/blossom` | $O(V^3)$ | $O(V)$ | Maximum cardinality matching in general (non-bipartite) graphs |
| **Gale-Shapley** | `jaal.matching/gale-shapley` | $O(V^2)$ | $O(V^2)$ | Stable marriage matching from ranked preferences |

---

## 7. Graph Transformations & Operations

All consolidated under `jaal.transform`:

| Operation | Functions | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Transpose & Directionality** | `transpose`, `to-directed`, `to-undirected`, `add-self-loops`, `remove-self-loops` | $O(1)$ / $O(V + E)$ | $O(1)$ / $O(V + E)$ | Constant-time transpose; direction and self-loop conversions |
| **Node & Edge Mapping / Relabeling** | `map-nodes`, `map-nodes-indexed`, `update-node`, `map-edges`, `map-edges-indexed`, `update-edge`, `relabel-nodes`, `normalize-node-ids` | $O(V + E)$ | $O(V + E)$ | Data transformations, ID remapping, and `0..n-1` normalization |
| **Filtering & Extraction** | `filter-nodes`, `filter-nodes-indexed`, `filter-edges`, `subgraph`, `ego-graph` | $O(V + E)$ | $O(V + E)$ | Predicate filtering, induced subgraphs, and $k$-hop neighborhoods |
| **Contraction & Quotient** | `contract`, `quotient-graph` | $O(V + E)$ | $O(V + E)$ | Merge two vertices or contract equivalence classes of a partition |
| **Transitive Closure & Reduction** | `transitive-closure`, `transitive-reduction` | $O(V(V + E))$ | $O(V^2)$ | Full reachability closure (DAG DP + cyclic/undirected BFS) and minimal equivalent DAG |
| **Set Operations** | `union`, `compose`, `intersection`, `difference`, `symmetric-difference`, `disjoint-union` | $O(V + E)$ | $O(V + E)$ | Algebraic graph combination; `disjoint-union` tags nodes `[0 u]` / `[1 v]` |
| **Complement** | `complement` | $O(V^2)$ | $O(V^2)$ | Inverse edge set on the same vertex set |
| **Graph Products** | `cartesian-product`, `tensor-product`, `strong-product`, `lexicographic-product` | $O(V_1 V_2 + \dots)$ | $O(V_1 V_2 + \dots)$ | Standard graph products over `[u v]` vertex pairs |
| **Power Graph** | `power` | $O(V(V + E))$ | $O(V^2)$ | Exact $k$-th power $G^k$ connecting vertices within distance $k$ |
| **Line Graph** | `line-graph` | $O(V + E)$ | $O(E)$ | Edge-to-vertex dual (`[u v]` directed, `#{u v}` undirected) |
| **Subgraph Check & Exact Isomorphism** | `subgraph?`, `isomorphic?` | $O(V!)$ worst case | $O(V)$ | Structural containment and degree-signature pruned backtracking isomorphism |

---

## 8. Graph Properties & Structural Analysis

All exposed via `jaal.property`:

| Property / Algorithm | Functions | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Structural Predicates** | `tree?`, `forest?`, `arborescence?`, `arborescence-root`, `branching?`, `complete?`, `regular?`, `minimum-degree`, `connected?`, `strongly-connected?`, `weakly-connected?` | $O(V + E)$–$O(V^2)$ | $O(V)$ | Core structural invariants for directed & undirected graphs |
| **Chordality & Exact PEO** | `chordal?`, `perfect-elimination-ordering`, `chordal-coloring`, `chordal-max-clique`, `chordal-max-independent-set` | $O(V + E)$ | $O(V + E)$ | Linear-time MCS + PEO recognition and exact chordal coloring, max clique, and max independent set |
| **Cyclicity, Cycle Basis & Girth** | `acyclic?`, `cyclic?`, `simple-cycles`, `cycle-basis`, `girth` | $O(V + E)$–$O((V + E)(C + 1))$ | $O(V + E)$ | Directed/undirected cycle checks, Johnson elementary directed cycles, BFS fundamental cycle basis, and shortest-cycle girth |
| **Bipartiteness** | `bipartite?`, `partition`, `two-coloring` | $O(V + E)$ | $O(V)$ | BFS 2-colorability test and `{:left #{...} :right #{...}}` partition |
| **Eulerian Paths & Circuits** | `has-eulerian-circuit?`, `has-eulerian-path?`, `eulerian-circuit`, `eulerian-path` | $O(V + E)$ | $O(V + E)$ | Existence tests and iterative Hierholzer construction |
| **Cliques (Bron-Kerbosch)** | `all-maximal-cliques`, `max-clique`, `k-cliques` | $O(3^{V/3})$ | $O(V)$ | Bron-Kerbosch with Tomita pivoting for maximal, maximum, and $k$-cliques |
| **Vertex Coloring** | `coloring-greedy`, `coloring-sdl`, `coloring-dsatur`, `coloring-exact`, `chordal-coloring`, `valid-coloring?` | $O(V + E)$–$O(k^V)$ | $O(V)$ | Welsh-Powell, Smallest-Degree-Last (SDL), DSatur, exact branch-and-bound, and linear-time chordal coloring |
| **Planarity, Embedding & Kuratowski** | `planar?`, `planar-embedding`, `embedding-faces`, `kuratowski-witness` | $O(V)$ test/embed, $O(E V)$ witness | $O(V)$ | Brandes' linear-time Left-Right planarity, Euler-verifiable combinatorial embedding, face tracing, and $K_5$/$K_{3,3}$ witness |
| **Tree Decomposition & Treewidth** | `tree-decomposition`, `treewidth-upper-bound`, `valid-tree-decomposition?` | $O(V^2)$–$O(V^3)$ | $O(V^2)$ | Min-degree and min-fill elimination heuristics + validity verifier |
| **Weisfeiler-Lehman Hashing** | `node-labels`, `graph-hash`, `wl-isomorphic?` | $O(k(V + E \log V))$ | $O(V)$ | Pure `.cljc` 128-bit hex structural fingerprint and 1-WL isomorphism test |

---

## 9. DAG & MultiGraph Algorithms

### Directed Acyclic Graphs (`jaal.dag`)

| Algorithm | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Topological Sort & Generations** | `topological-sort`, `topological-generations` | $O(V + E)$ | $O(V)$ | Total ordering and parallel dependency layers |
| **Longest (Critical) & Shortest Path** | `longest-path`, `shortest-path`, `single-source-distances` | $O(V + E)$ | $O(V)$ | Linear-time DP over topological order (negative weights & semiring `:opts`) |
| **DAG Transitive Ops** | `transitive-closure`, `transitive-reduction` | $O(V(V + E))$ | $O(V^2)$ | Reachability closure and minimal equivalent `DAG` |
| **DAG Queries** | `sources`, `sinks`, `ancestors`, `descendants`, `path-count`, `lowest-common-ancestors` | $O(V + E)$ | $O(V)$ | Structural reachability, path counting, and DAG LCA |

### MultiGraphs (`jaal.multi`)

| Algorithm | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Edge-ID Aware Traversal** | `bfs`, `dfs`, `fold-walk` | $O(V + E)$ | $O(V + E)$ | Tracks visited edge IDs so parallel edges are visited distinctly |
| **MultiGraph Eulerian Trails** | `has-eulerian-circuit?`, `has-eulerian-path?`, `eulerian-circuit`, `eulerian-path` | $O(V + E)$ | $O(V + E)$ | Iterative Hierholzer returning vectors of `edge-id`s |
| **Cycle Check & Topological Sort** | `cyclic?`, `acyclic?`, `topological-sort` | $O(V + E)$ | $O(V)$ | Parallel-edge aware cycle checks (e.g., undirected parallel edges form 2-cycles) |

---

## 10. Centrality, Health & Approximation

### Centrality (`jaal.centrality`)

| Metric | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Degree Centrality** | `degree`, `degree-total` | $O(V)$ | $O(V)$ | In-degree, out-degree, and total normalized degree |
| **Closeness & Harmonic** | `closeness`, `harmonic` | $O(V(V + E) \log V)$ | $O(V)$ | Distance-based importance (optional Wasserman-Faust; harmonic handles disconnected graphs) |
| **Node & Edge Betweenness** | `betweenness`, `edge-betweenness` | $O(V(V + E) \log V)$ | $O(V + E)$ | Exact Brandes algorithm (weighted & unweighted) |
| **PageRank & HITS** | `pagerank`, `personalized-pagerank`, `hits` | $O(k(V + E))$ | $O(V)$ | Dangling-node-aware PageRank (with optional `:personalization` teleportation vector) and Kleinberg hub/authority scores |
| **Spectral & Attenuated** | `eigenvector`, `katz`, `alpha` | $O(k(V + E))$ | $O(V)$ | Shifted Perron-Frobenius eigenvector, Katz, and Bonacich alpha centrality |

### Network Health (`jaal.health`)

| Metric | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Distance Geometry** | `eccentricity`, `eccentricities`, `diameter`, `radius`, `center`, `periphery`, `pseudo-periphery`, `average-path-length` | $O(V(V + E) \log V)$ | $O(V)$ | Exact eccentricities, diameter, radius, center, periphery, pseudo-periphery, and average shortest path |
| **Efficiency** | `efficiency`, `global-efficiency`, `local-efficiency`, `average-local-efficiency` | $O(V(V + E) \log V)$ | $O(V)$ | Latora-Marchiori pairwise, global, and neighborhood fault-tolerance metrics |
| **Assortativity** | `assortativity` | $O(V + E)$ | $O(V)$ | Newman degree assortativity coefficient $r \in [-1, 1]$ |

### Link Prediction (`jaal.link-prediction`) 

| Metric / Helper | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Neighborhood Overlap** | `common-neighbors`, `jaccard`, `salton` (`cosine`), `sorensen`, `hub-promoted`, `hub-depressed`, `leicht-holme-newman` | $O(d_u + d_v)$ | $O(1)$ on `CSRGraph` | Zero-allocation two-pointer sorted-slice merge on `CSRGraph` |
| **Degree-Weighted Overlap** | `adamic-adar`, `resource-allocation` | $O(d_u + d_v)$ | $O(1)$ on `CSRGraph` | Weights shared neighbors by $1 / \ln(\deg w)$ or $1 / \deg w$ |
| **Preferential Attachment** | `preferential-attachment` | $O(1)$ | $O(1)$ | Product of vertex degrees $\deg(u) \cdot \deg(v)$ |
| **Batch Scoring & Ranking** | `score-pairs`, `predict-links` | $O(|P| \cdot \bar{d})$ | $O(|P|)$ | Scores explicit pairs or non-edges (`:all` or `:two-hop`) with `:min-score` and `:top-k` |

### Approximation Algorithms (`jaal.approximate`)

| Algorithm | Function | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Multi-Sweep Diameter** | `diameter` | $O(k(V + E) \log V)$ | $O(V)$ | Double-BFS/Dijkstra lower bound on graph diameter |
| **Sampled Centralities** | `betweenness`, `closeness`, `harmonic` | $O(k(V + E) \log V)$ | $O(V)$ | Sampled Brandes and Eppstein-Wang pivot approximations |
| **Sampled Path & Efficiency** | `average-path-length`, `global-efficiency` | $O(k(V + E) \log V)$ | $O(V)$ | Pivot-sampled distance and efficiency estimates |
| **Wedge-Sampled Transitivity** | `transitivity` | $O(V + k)$ | $O(V)$ | Fast global clustering coefficient estimate via wedge sampling |
| **2-Approx Vertex Cover** | `vertex-cover` | $O(V + E)$ | $O(V)$ | Gavril 2-approximation via maximal matching |
| **Greedy Max Clique** | `max-clique` | $O(V + E)$ | $O(V)$ | High-degree greedy clique lower bound |
| **2-Approx Metric $K$-Center** | `k-center` | $O(k(V + E) \log V)$ | $O(V)$ | Gonzalez farthest-first 2-approximation returning `:centers`, `:radius`, and `:assignments` |
| **Tree Decomposition Heuristics** | `tree-decomposition`, `treewidth-upper-bound` | $O(V^2)$–$O(V^3)$ | $O(V^2)$ | Re-exported min-degree / min-fill treewidth upper bounds |

---

## 11. Community Detection & Metrics

All exposed via `jaal.community`:

| Algorithm / Metric | Functions | Time | Space | Notes |
| :--- | :--- | :--- | :--- | :--- |
| **Label Propagation** | `label-propagation` | $O(k E)$ | $O(V)$ | Fast near-linear asynchronous label clustering |
| **Louvain** | `louvain`, `louvain-hierarchical` | $O(E \log V)$ | $O(V)$ | Multi-level modularity optimization (flat & dendrogram) |
| **Leiden** | `leiden`, `leiden-hierarchical` | $O(E \log V)$ | $O(V)$ | Connectedness-guaranteed modularity optimization with refinement phase |
| **Walktrap** | `walktrap`, `walktrap-hierarchical` | $O(V^2 \log V)$ | $O(V^2)$ | Random-walk similarity with Ward hierarchical merging |
| **Infomap** | `infomap` | $O(k E)$ | $O(V)$ | Map-equation information-theoretic flow compression over PageRank |
| **Girvan-Newman** | `girvan-newman`, `girvan-newman-hierarchical` | $O(E^2 V)$ | $O(V^2)$ | Divisive edge-betweenness dendrogram |
| **Clique Percolation** | `clique-percolation`, `overlapping->partition` | $O(3^{V/3})$ | $O(V^2)$ | Overlapping $k$-clique communities + crisp partition projection |
| **Fluid Communities** | `fluid-communities` | $O(k E)$ | $O(V)$ | Exact $k$-community fluid-density propagation |
| **Local Community** | `local-community` | $O(S \cdot E_S)$ | $O(S)$ | Seed-set fitness maximization around local query nodes |
| **Quality & Structural Metrics** | `modularity`, `nmi`, `density`, `community-density`, `average-community-density`, `triangles-per-node`, `count-triangles`, `clustering-coefficient`, `average-clustering-coefficient`, `transitivity` | $O(V + E)$–$O(E^{3/2})$ | $O(V)$ | Partition quality, clustering, and triangle statistics |
| **Partition Helpers** | `for-node`, `nodes-in`, `sizes`, `largest`, `merge-communities`, `normalize-partition` | $O(V)$ | $O(V)$ | Querying, merging, and canonicalizing community assignments |

---

## 12. Generators, Grids & Mazes

| Family | Namespace | Included Generators / Utilities |
| :--- | :--- | :--- |
| **Classic & Named Graphs** | `jaal.generator.classic` | `empty-graph`, `complete`, `path`, `cycle-graph`, `star`, `wheel`, `complete-bipartite`, `grid-2d`, `kary-tree`, `binary-tree`, `complete-kary`, `caterpillar`, `hypercube`, `ladder`, `circular-ladder`, `prism`, `mobius-ladder`, `friendship`, `windmill`, `book`, `crown`, `turan`, `lollipop`, `barbell`, Platonic solids (`tetrahedron`, `cube`, `octahedron`, `dodecahedron`, `icosahedron`), `petersen`, `sedgewick-maze`, `tutte` |
| **Random & Block Models** | `jaal.generator.random` | `erdos-renyi-gnp`, `erdos-renyi-gnm`, `barabasi-albert`, `watts-strogatz`, `random-tree` (Prüfer), `random-regular`, `configuration-model`, `randomize-degree-sequence`, `power-law-graph`, `geometric`, `geometric-nd`, `waxman`, `sbm`, `sbm-with-labels`, `dcsbm`, `hsbm`, `kronecker`, `kronecker-general`, `rmat` |
| **2D & Toroidal Grids** | `jaal.grid` | `from-2d`, `to-graph`, `get-cell`, `find-node`, `coord->id`, `id->coord`, topologies (`rook`, `bishop`, `queen`, `knight`), walkability predicates (`always`, `avoiding`, `walkable`, `including`), Euclidean & toroidal heuristics (`manhattan-distance`, `chebyshev-distance`, `octile-distance`, `toroidal-*`) |
| **Maze Generators** | `jaal.generator.maze` | `binary-tree`, `sidewinder`, `recursive-backtracker`, `hunt-and-kill`, `aldous-broder`, `wilson`, `kruskal`, `prim-simplified`, `prim-true`, `ellers`, `growing-tree`, `recursive-division` |

---

## 13. Pure Rendering & I/O

Every serializer, parser, and renderer operates strictly on pure strings and Clojure data (`graph <-> string/data`) with zero runtime dependencies and full `.cljc` portability.

| Format | Namespace | Functions | Notes |
| :--- | :--- | :--- | :--- |
| **Graphviz DOT** | `jaal.render.dot` | `to-dot` | Supports `Graph`, `DAG`, and `MultiGraph`, node/edge styling, highlights, and clusters |
| **Mermaid.js** | `jaal.render.mermaid` | `to-mermaid` | Supports `Graph`, `DAG`, and `MultiGraph`, shapes, highlights, and subgraphs |
| **ASCII / Unicode** | `jaal.render.ascii` | `maze->ascii`, `grid->ascii`, `graph->ascii` | Box-drawing terminal rendering for mazes, 2D grids, and graph adjacency |
| **Native EDN** | `jaal.io.edn` | `to-data`, `from-data`, `serialize`, `parse` | Lossless round-trip serialization for `Graph`, `DAG`, and `MultiGraph` |
| **Edge & Adjacency Lists** | `jaal.io.list` | `to-edge-list`, `from-edge-list`, `to-adjacency-list`, `from-adjacency-list`, `serialize-*`, `parse-*` | Pure data and text edge-list / adjacency-list codecs |
| **Adjacency Matrix** | `jaal.io.matrix` | `to-matrix`, `from-matrix`, `serialize`, `parse` | Dense matrix data & text conversion |
| **JSON Data Adapters** | `jaal.io.json` | `to-d3`/`from-d3`, `to-cytoscape`/`from-cytoscape`, `to-vis`/`from-vis`, `to-networkx`/`from-networkx` | Zero-dep Clojure-map adapters for common graph visualization & NetworkX schemas |
| **TGF** | `jaal.io.tgf` | `serialize`, `parse` | Trivial Graph Format |
| **GraphML 1.0** | `jaal.io.graphml` | `serialize`, `parse` | Pure `.cljc` GraphML XML serializer and parser |

---

## Scope & Design Boundaries

To keep core `jaal` sharp, zero-dependency, and idiomatic to Clojure, the following are intentionally kept out of core:

* **Inductive FGL-style graph wrappers** — `jaal`'s dual-adjacency `Graph` is already purely functional and immutable.
* **Niche / legacy binary & text formats** (`GDF`, `GEXF`, `LEDA`, `Pajek`, `Graph6`, `Sparse6`, `Matrix Market`) — excluded unless needed.
* **Multi-protocol graph hierarchies** — favors explicit concrete models (`Graph`, `CSRGraph`, `DAG`, `MultiGraph`) and explicit conversions (`csr/from-graph`, `csr/to-graph`, `dag/to-graph`, `multi/to-graph`).
