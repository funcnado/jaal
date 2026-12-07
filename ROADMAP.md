# Jaal Roadmap & Algorithm Checklist

Parallel implementation tracker modeled after [YogEx's Algorithm Catalog](https://github.com/code-shoily/yog_ex/blob/main/ALGORITHMS.md), tailored for idiomatic, zero-dependency, `.cljc`-portable Clojure.

## Overall Progress

```text
Overall: [███████████████████▌] 117 / 120 (97.5%)
```

| # | Category | Progress | Done |
|---|----------|----------|------|
| 1 | [Core Model & Data Structures](#1-core-model--data-structures) | `██████████` | 6 / 6 (100%) |
| 2 | [Traversal & Search](#2-traversal--search) | `██████████` | 9 / 9 (100%) |
| 3 | [Pathfinding](#3-pathfinding) | `██████████` | 16 / 16 (100%) |
| 4 | [Connectivity & Components](#4-connectivity--components) | `██████████` | 9 / 9 (100%) |
| 5 | [Spanning Trees](#5-spanning-trees) | `██████████` | 6 / 6 (100%) |
| 6 | [Flow, Cuts & Matching](#6-flow-cuts--matching) | `██████████` | 12 / 12 (100%) |
| 7 | [Graph Transformations & Operations](#7-graph-transformations--operations) | `██████████` | 13 / 13 (100%) |
| 8 | [Graph Properties](#8-graph-properties) | `██████████` | 10 / 10 (100%) |
| 9 | [DAG & MultiGraph Models](#9-dag--multigraph-models) | `██████████` | 8 / 8 (100%) |
| 10 | [Centrality, Health & Approximation](#10-centrality-health--approximation) | `██████████` | 7 / 7 (100%) |
| 11 | [Community Detection & Metrics](#11-community-detection--metrics) | `██████████` | 10 / 10 (100%) |
| 12 | [Generators, Builders & Mazes](#12-generators-builders--mazes) | `██████████` | 5 / 5 (100%) |
| 13 | [Rendering & Focused I/O](#13-rendering--focused-io) | `██████████` | 6 / 6 (100%) |
| 14 | [Layouts & Visualization *(Candidate Spin-off)*](#14-layouts--visualization-candidate-spin-off) | `░░░░░░░░░░` | 0 / 3 (0%) |

> **Status Legend:** `[x]` Implemented & tested (unit + PBT where applicable) · `[ ]` Planned

---

## 1. Core Model & Data Structures
`██████████` **6 / 6**

- [x] **Core `Graph` Model** (`jaal.model`, `jaal.core`) — Dual adjacency maps (`out-edges` + `in-edges`), directed/undirected, constructors, queries, unit + `test.check` PBT
- [x] **O(1) Transpose** (`jaal.model/transpose`) — Constant-time edge reversal via adjacency map swap
- [x] **Pairing Heap** (`jaal.internal.pairing-heap`) — Persistent priority queue for Dijkstra/A*/Prim (`insert`: O(1), `pop-min`: O(log n) amortized)
- [x] **Disjoint Set** (`jaal.disjoint-set`) — Functional Union-Find with path compression & union by rank (`find`/`union`: O(α(n)))
- [x] **Portable FIFO Queue** (`jaal.internal.queue`) — `.cljc` wrapper over `PersistentQueue` / `#queue []` for O(1) BFS
- [x] **HyperLogLog** (`jaal.internal.hll`) — Fixed-space cardinality estimator for approximate reachability (`O(1)` add/count)

---

## 2. Traversal & Search
`██████████` **9 / 9**

- [x] **BFS** (`jaal.traversal`) — Breadth-first exploration — *O(V+E) time, O(V) space*
- [x] **DFS** (`jaal.traversal`) — Depth-first exploration (pre-order / post-order) — *O(V+E) time, O(V) space*
- [x] **Fold Walk** (`jaal.traversal`) — Stateful traversal with `:continue` / `:stop` / `:halt` control — *O(V+E) time, O(V) space*
- [x] **Find Path / BFS Path** (`jaal.traversal`) — Unweighted shortest/any path reconstruction — *O(V+E) time, O(V) space*
- [x] **Best-First Walk** (`jaal.traversal`) — Priority-guided traversal — *O((V+E) log V) time, O(V) space*
- [x] **Random Walk** (`jaal.traversal`) — Stochastic path exploration — *O(k) time, O(1) space*
- [x] **Implicit Search** (`jaal.traversal.implicit`) — On-demand traversal/search over `neighbors-fn` (grids, state spaces) — *O((V+E) log V) time, O(V) space*
- [x] **Kahn's Topological Sort** (`jaal.traversal.sort`) — BFS-based topological ordering — *O(V+E) time, O(V) space*
- [x] **Lexicographical Topological Sort** (`jaal.traversal.sort`) — Deterministic min-order topological sort — *O((V+E) log V) time, O(V) space*

---

## 3. Pathfinding
`██████████` **16 / 16**

- [x] **Path Utilities** (`jaal.pathfinding.path`) — Path reconstruction, weight totals, edge lists — *O(V) time, O(V) space*
- [x] **Unweighted SSSP** (`jaal.pathfinding`) — BFS shortest path without heap — *O(V+E) time, O(V) space*
- [x] **All-Pairs Unweighted** (`jaal.pathfinding.all-pairs`) — Multi-source BFS all-pairs shortest paths — *O(V(V+E)) time, O(V²) space*
- [x] **Dijkstra** (`jaal.pathfinding.dijkstra`) — Single-source shortest path & implicit Dijkstra, non-negative weights — *O((V+E) log V) time, O(V) space*
- [x] **A\*** (`jaal.pathfinding.a-star`) — Heuristic-guided shortest path & implicit A\* — *O((V+E) log V) time, O(V) space*
- [x] **Bidirectional BFS & Dijkstra** (`jaal.pathfinding.bidirectional`) — Faster single-pair shortest path — *O(V+E) / O((V+E) log V) time, O(V) space*
- [x] **Bellman-Ford** (`jaal.pathfinding.bellman-ford`) — Negative weights & negative cycle detection — *O(VE) time, O(V) space*
- [x] **Floyd-Warshall** (`jaal.pathfinding.all-pairs`) — Dense all-pairs shortest paths — *O(V³) time, O(V²) space*
- [x] **Johnson's** (`jaal.pathfinding.all-pairs`) — Sparse all-pairs shortest paths — *O(V² log V + VE) time, O(V²) space*
- [x] **Widest Path** (`jaal.pathfinding.dijkstra`) — Maximum bottleneck capacity path — *O((V+E) log V) time, O(V) space*
- [x] **Yen's K-Shortest** (`jaal.pathfinding.yen`) — K shortest loopless paths — *O(k·V·(E + V log V)) time, O(kV) space*
- [x] **Brandes SSSP** (`jaal.pathfinding.brandes`) — Single-source shortest-path dependency accumulation — *O(VE) time, O(V²) space*
- [x] **Chinese Postman** (`jaal.pathfinding.chinese-postman`) — Shortest closed route visiting every edge — *O(k(E + V log V) + k²·2^k) time*
- [x] **LCA (Binary Lifting)** (`jaal.pathfinding.lca`) — Lowest common ancestor in trees — *O(V log V) preprocess, O(log V) query*
- [x] **Distance Matrix** (`jaal.pathfinding.all-pairs`) — POI distance matrix (auto Dijkstra / Floyd-Warshall) — *O(V²) space*
- [x] **Suurballe's** (`jaal.pathfinding.disjoint`) — Two edge-disjoint shortest paths of minimum total cost — *O((V+E) log V) time, O(V) space*

---

## 4. Connectivity & Components
`██████████` **9 / 9**

- [x] **Connected Components** (`jaal.connectivity`) — Undirected connected components — *O(V+E) time, O(V) space*
- [x] **Weakly Connected Components** (`jaal.connectivity`) — Directed components ignoring edge direction — *O(V+E) time, O(V) space*
- [x] **Tarjan's SCC** (`jaal.connectivity.scc`) — Single-pass iterative strongly connected components — *O(V+E) time, O(V) space*
- [x] **Kosaraju's SCC** (`jaal.connectivity.scc`) — Two-pass iterative strongly connected components (uses O(1) `transpose`) — *O(V+E) time, O(V) space*
- [x] **Tarjan's Bridges** (`jaal.connectivity.analysis`) — Cut edges whose removal disconnects components — *O(V+E) time, O(V) space*
- [x] **Tarjan's Articulation Points** (`jaal.connectivity.analysis`) — Cut vertices — *O(V+E) time, O(V) space*
- [x] **K-Core** (`jaal.connectivity.k-core`) — Core decomposition, degeneracy & shell decomposition — *O(V+E) time, O(V) space*
- [x] **Exact Reachability** (`jaal.connectivity.reachability`) — Ancestor/descendant counts (DAG DP + SCC condensation) — *O(V(V+E)) time, O(V²) space*
- [x] **HLL Reachability** (`jaal.connectivity.reachability`) — HyperLogLog approximate reachability — *O(V+E) time, O(V) space*

---

## 5. Spanning Trees
`██████████` **6 / 6**

- [x] **Kruskal's** (`jaal.mst`) — MST via edge sorting + Disjoint Set — *O(E log E) time, O(V) space*
- [x] **Prim's** (`jaal.mst`) — MST via vertex growing + Pairing Heap — *O(E log V) time, O(V) space*
- [x] **Borůvka's** (`jaal.mst`) — Component-merging MST — *O(E log V) time, O(V) space*
- [x] **Maximum Spanning Tree** (`jaal.mst`) — Maximum-weight spanning tree — *O(E log E) time, O(V) space*
- [x] **Edmonds'** (`jaal.mst.edmonds`) — Minimum spanning arborescence (directed) — *O(VE) time, O(V) space*
- [x] **Wilson's** (`jaal.mst.wilson`) — Uniform random spanning tree — *O(V) hit time, O(V) space*

---

## 6. Flow, Cuts & Matching
`██████████` **12 / 12**

- [x] **Edmonds-Karp** (`jaal.flow.max-flow`) — Maximum flow via BFS augmenting paths — *O(VE²) time, O(V+E) space*
- [x] **Dinic's** (`jaal.flow.max-flow`) — Maximum flow via level graphs & blocking flow — *O(V²E) time, O(V+E) space*
- [x] **Push-Relabel** (`jaal.flow.max-flow`) — Preflow-push maximum flow — *O(V³) time, O(V+E) space*
- [x] **Successive Shortest Path** (`jaal.flow.min-cost`) — Min-cost max-flow — *O(F·E log V) time, O(V+E) space*
- [x] **Network Simplex** (`jaal.flow.min-cost`) — Large-instance minimum-cost flow — *Empirically near-polynomial, O(V+E) space*
- [x] **Stoer-Wagner** (`jaal.flow.min-cut`) — Deterministic global minimum cut — *O(V·E log V) time, O(V²) space*
- [x] **Karger-Stein** (`jaal.flow.min-cut`) — Randomized global minimum cut — *O(V² log³ V) time, O(V+E) space*
- [x] **Gomory-Hu Tree** (`jaal.flow.min-cut`) — All-pairs minimum cuts (Gusfield's algorithm) — *O(V · MaxFlow) time, O(V+E) space*
- [x] **Hopcroft-Karp** (`jaal.matching`) — Maximum bipartite matching — *O(E√V) time, O(V) space*
- [x] **Hungarian** (`jaal.matching`) — Minimum/maximum weighted bipartite matching — *O(V³) time, O(V²) space*
- [x] **Blossom** (`jaal.matching`) — Maximum matching in general graphs — *O(V³) time, O(V) space*
- [x] **Gale-Shapley** (`jaal.matching`) — Stable marriage matching — *O(V²) time, O(V²) space*

---

## 7. Graph Transformations & Operations
`██████████` **13 / 13** *(consolidated under `jaal.transform`)*

- [x] **Subgraph & Ego Graph** (`jaal.transform`) — Induced subgraph by node IDs & k-hop neighborhood — *O(V+E) time*
- [x] **Filter Nodes & Filter Edges** (`jaal.transform`) — Predicate-based filtering — *O(V+E) / O(E) time*
- [x] **Map Nodes, Map Edges & Relabel** (`jaal.transform`) — Transform node/edge data, updates, relabeling & ID normalization — *O(V+E) time*
- [x] **Contract & Quotient Graph** (`jaal.transform`) — Merge two nodes / partition-based contraction — *O(V+E) time*
- [x] **Transitive Closure** (`jaal.transform`) — Full reachability closure (DAG DP + cyclic/undirected BFS) — *O(V(V+E)) time*
- [x] **Transitive Reduction** (`jaal.transform`) — Minimal equivalent DAG — *O(V(V+E)) time*
- [x] **Set Operations** (`jaal.transform`) — Union, Intersection, Difference, Symmetric Difference — *O(V+E) time*
- [x] **Disjoint Union** (`jaal.transform`) — Re-indexed union avoiding node ID collisions (`[0 u]` / `[1 v]`) — *O(V+E) time*
- [x] **Graph Complement** (`jaal.transform`) — Inverse edge set — *O(V²) time, O(V²) space*
- [x] **Graph Products & Composition** (`jaal.transform`) — Cartesian, Tensor, Strong, Lexicographic products & Compose — *O(V₁V₂ + ...)*
- [x] **Power Graph** (`jaal.transform`) — Exact k-th power of a graph — *O(V(V+E)) time*
- [x] **Line Graph** (`jaal.transform`) — Edge-to-vertex dual (`[u v]` directed / `#{u v}` undirected) — *O(V+E) time, O(E) space*
- [x] **Subgraph Check & Exact Isomorphism** (`jaal.transform`) — Structural containment & equality (with self-loop checks) — *O(V!) worst case*

---

## 8. Graph Properties
`██████████` **10 / 10**

- [x] **Bipartite Check & Partition** (`jaal.property.bipartite`) — 2-colorability test, 2-coloring & partition assignment — *O(V+E) time, O(V) space*
- [x] **Acyclicity Test** (`jaal.property.cyclicity`) — Cycle detection (directed & undirected) — *O(V+E) time, O(V) space*
- [x] **Eulerian Path & Circuit** (`jaal.property.eulerian`) — Existence checks & iterative Hierholzer construction — *O(V+E) time, O(V) space*
- [x] **Bron-Kerbosch & Max Clique** (`jaal.property.clique`) — All maximal cliques, k-cliques & largest clique (Tomita pivoting) — *O(3^(V/3)) time, O(V) space*
- [x] **Structural Checks** (`jaal.property.structure`) — Complete (Kₙ), Regular, Tree, Forest, Arborescence, Branching, Connectivity — *O(V+E)–O(V²) time*
- [x] **Chordality Test** (`jaal.property.structure`) — Linear-time MCS + Perfect Elimination Ordering verification — *O(V+E) time, O(V) space*
- [x] **Planarity Test, Embedding & Kuratowski Witness** (`jaal.property.planarity`) — Exact DMP face-splitting planarity, Euler-verifiable combinatorial embedding & K5/K3,3 witness — *O(V²) time, O(V+E) space*
- [x] **Graph Coloring** (`jaal.property.coloring`) — Welsh-Powell greedy, DSatur & exact branch-and-bound vertex coloring — *O(V²)–O(k^V) time, O(V) space*
- [x] **Tree Decomposition** (`jaal.property.tree-decomposition`) — Min-degree / min-fill construction, treewidth upper bound & validity checking — *O(V²)–O(V³) time, O(V²) space*
- [x] **Weisfeiler-Lehman Hash & Isomorphism** (`jaal.property.wl`) — Pure `.cljc` 128-bit structural fingerprinting & 1-WL test — *O(k(V+E log V)) time, O(V) space*

---

## 9. DAG & MultiGraph Models
`██████████` **8 / 8**

- [x] **`DAG` Model** (`jaal.dag`) — Acyclicity-enforced wrapper over `Graph` with O(1) `to-graph`
- [x] **DAG Topological Sort & Generations** (`jaal.dag.algorithm`) — Total ordering & parallel layer grouping — *O(V+E) time*
- [x] **DAG Longest (Critical) & Shortest Path** (`jaal.dag.algorithm`) — DP over topological order (supports negative weights) — *O(V+E) time*
- [x] **DAG Queries** (`jaal.dag.algorithm`) — Sources, Sinks, Ancestors, Descendants, Single-Source Distances, Path Count, O(V+E) LCA
- [x] **`MultiGraph` Model** (`jaal.multi`, `jaal.multi.model`) — Edge-ID indexed parallel edges + `to-graph` collapse (`min`, `max`, `+`, custom fn)
- [x] **MultiGraph Traversal** (`jaal.multi.traversal`) — Edge-ID aware BFS, DFS & Fold Walk — *O(V+E) time*
- [x] **MultiGraph Eulerian Path & Circuit** (`jaal.multi.eulerian`) — Iterative Hierholzer's algorithm with edge IDs — *O(V+E) time*
- [x] **MultiGraph Cycle Check & Topological Sort** (`jaal.multi`) — Parallel-edge aware checks — *O(V+E) time*

---

## 10. Centrality, Health & Approximation
`██████████` **7 / 7**

- [x] **Degree Centrality** (`jaal.centrality`) — In/out/total degree centrality — *O(V) time, O(V) space*
- [x] **Closeness & Harmonic Centrality** (`jaal.centrality`) — Distance-based importance (with optional Wasserman-Faust correction & disconnected support) — *O(V(V+E) log V) time*
- [x] **Betweenness Centrality** (`jaal.centrality`) — Node & edge bridge/gatekeeper detection via Brandes — *O(V(V+E) log V) time, O(V²) space*
- [x] **PageRank & HITS** (`jaal.centrality`) — Dangling-aware link-quality & hub/authority scores — *O(k(V+E)) time, O(V) space*
- [x] **Eigenvector, Katz & Alpha Centrality** (`jaal.centrality`) — Shifted Perron-Frobenius spectral & attenuated influence models — *O(k(V+E)) time, O(V) space*
- [x] **Graph Health Metrics** (`jaal.health`) — Diameter, Radius, Eccentricity, Assortativity, Average Path Length, Pairwise, Global & Local Efficiency
- [x] **Approximation Algorithms** (`jaal.approximate`) — Multi-sweep Diameter, Sampled Betweenness/Closeness/Harmonic, Pivot APL/Efficiency, Wedge Transitivity, 2-Approx Vertex Cover, Greedy Max Clique & Tree Decomposition

---

## 11. Community Detection & Metrics
`██████████` **10 / 10**

- [x] **Community Metrics** (`jaal.community.metrics`) — Modularity, NMI, Density, Community Density, Transitivity, Local & Average Clustering, Triangle Count
- [x] **Label Propagation** (`jaal.community.label-propagation`) — Fast near-linear asynchronous clustering — *O(kE) time, O(V) space*
- [x] **Louvain** (`jaal.community.louvain`) — Hierarchical modularity optimization — *O(E log V) time, O(V) space*
- [x] **Leiden** (`jaal.community.leiden`) — Connectedness-guaranteed modularity optimization with refinement phase — *O(E log V) time, O(V) space*
- [x] **Walktrap** (`jaal.community.walktrap`) — Random-walk hierarchical communities (Ward merging) — *O(V² log V) time, O(V²) space*
- [x] **Infomap** (`jaal.community.infomap`) — Map-equation information-theoretic communities over PageRank flow — *O(kE) time, O(V) space*
- [x] **Girvan-Newman** (`jaal.community.girvan-newman`) — Divisive edge-betweenness dendrogram — *O(E²V) time, O(V²) space*
- [x] **Clique Percolation** (`jaal.community.clique-percolation`) — Overlapping k-clique communities — *O(3^(V/3)) time, O(V²) space*
- [x] **Fluid Communities** (`jaal.community.fluid`) — Exact k-partition fluid-density propagation — *O(kE) time, O(V) space*
- [x] **Local Community** (`jaal.community.local`) — Seed-set fitness maximization — *O(S · E_S) time, O(S) space*

---

## 12. Generators, Builders & Mazes
`██████████` **5 / 5**

- [x] **Classic Graphs** (`jaal.generator.classic`) — Complete, Cycle, Path, Star, Wheel, Complete Bipartite, Trees (Binary, K-ary, Complete K-ary, Caterpillar), Grid 2D, Petersen, Empty, Hypercube, Ladders (Standard/Circular/Prism/Möbius), Friendship, Windmill, Book, Crown, Turán, Platonic Solids (Tetrahedron, Cube, Octahedron, Dodecahedron, Icosahedron), Lollipop, Barbell, Tutte, Sedgewick
- [x] **Random Graphs** (`jaal.generator.random`) — Erdős-Rényi (GNP/GNM), Barabási-Albert, Watts-Strogatz, Random Tree (Prüfer), Random Regular, Configuration Model, Degree-Preserving Randomization, Power Law, Geometric (2D & N-D), Waxman
- [x] **Block & Matrix Random Models** (`jaal.generator.random`) — SBM, DCSBM, HSBM, Kronecker (2×2 & General), R-MAT
- [x] **Grid Builders** (`jaal.grid`) — 2D Grid & Toroidal Grid Builders (`rook`, `bishop`, `queen`, `knight`, custom offsets, walkability predicates & distance heuristics; labeled/live builders omitted as redundant in idiomatic Clojure)
- [x] **Maze Generators** (`jaal.generator.maze`) — Binary Tree, Sidewinder, Recursive Backtracker, Hunt-and-Kill, Aldous-Broder, Wilson's, Kruskal's, Prim's (Simplified & True), Eller's, Growing Tree, Recursive Division

---

## 13. Rendering & Focused I/O
`██████████` **6 / 6** *(100% pure `.cljc` string/data — zero runtime dependencies)*

- [x] **DOT Export** (`jaal.render.dot`) — Graphviz DOT output (`Graph`, `DAG` & `MultiGraph`, highlights & cluster subgraphs)
- [x] **Mermaid Export** (`jaal.render.mermaid`) — Mermaid.js diagram output (`Graph`, `DAG` & `MultiGraph`, shapes, highlights & subgraphs)
- [x] **ASCII / Unicode Render** (`jaal.render.ascii`) — Terminal box-drawing maze, grid & graph adjacency visualization
- [x] **EDN & Adjacency List/Matrix** (`jaal.io.edn`, `jaal.io.list`, `jaal.io.matrix`) — Lossless native EDN (`Graph`/`DAG`/`MultiGraph`), edge/adjacency lists & adjacency matrices
- [x] **JSON Data Adapters** (`jaal.io.json`) — Zero-dep data-shape converters (D3, Cytoscape, Vis.js, NetworkX node-link)
- [x] **TGF & GraphML** (`jaal.io.tgf`, `jaal.io.graphml`) — Pure `.cljc` Trivial Graph Format & GraphML 1.0 XML serializer/parser

---

## 14. Layouts & Visualization *(Candidate Spin-off)*
`░░░░░░░░░░` **0 / 3**

> Potential companion library (`jaal-viz` / `jaal-draw`) if visual/viewer opinions grow beyond pure math.

- [ ] **Geometric Layouts** — Circular, Random, Grid, Shell, Multipartite, Manual coordinates
- [ ] **Force-Directed & Planar Layouts** — Spring (Fruchterman-Reingold + Barnes-Hut O(V log V)), Tutte barycentric
- [ ] **Geometry Helpers & SVG Render** — Bounding boxes/anchors, pure SVG output (curved parallel edges, self-loops, arrowheads)

---

## Intentionally Out of Scope

Deliberately omitted from `jaal` (relative to `yog_ex`) to keep the library sharp, zero-dep, and idiomatic to Clojure:

- **Inductive FGL-style graphs** (`Yog.Functional.*`) — `jaal`'s dual-adjacency representation is already purely functional and immutable.
- **Legacy / niche file format parsers** (`GDF`, `GEXF`, `LEDA`, `Pajek`, `Graph6`, `Sparse6`, `Matrix Market`) — excluded unless there is real demand.
- **Multi-protocol graph hierarchies** (Loom/Ubergraph style) — favoring explicit concrete models (`Graph`, `DAG`, `MultiGraph`) and explicit conversions (`dag/to-graph`, `multi/to-graph`).
