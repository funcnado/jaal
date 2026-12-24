# Changelog

All notable changes to Jaal will be documented in this file.

## 0.4.0 — 2026-12-24

### Added
- **Personalized PageRank (`jaal.centrality`)**: Added `:personalization` teleportation-vector support to `pagerank` and a `personalized-pagerank` helper accepting `{node weight}` maps or seed collections, with zero-repack `CSRGraph` support.
- **Graph Center, Periphery & Pseudo-Periphery (`jaal.health`)**: Added `eccentricities`, `center`, `periphery`, and `pseudo-periphery` alongside `eccentricity`, `diameter`, and `radius`.
- **Metric $K$-Center (`jaal.approximate`)**: Added Gonzalez's 2-approximation farthest-first `k-center` returning `{:centers :radius :assignments}` with deterministic `:start` / `:seed` support.
- **Elementary Simple Cycles (`jaal.property`)**: Added iterative Johnson's algorithm (`simple-cycles`) for enumerating all elementary directed cycles in $O((V + E)(C + 1))$ with an optional `:max-cycles` cap.
- **Negative-Cycle Witness (`jaal.pathfinding`)**: Added `negative-cycle` to Bellman-Ford, extracting a simple negative-weight cycle `{:nodes [v0 ... v0], :weight total}` either globally or reachable from a given source.
- **Chordal Exact Algorithms & SDL Coloring (`jaal.property`)**: Added linear-time `chordal-coloring`, `chordal-max-clique`, and `chordal-max-independent-set` via Perfect Elimination Ordering, plus $O(V + E)$ Smallest-Degree-Last greedy coloring (`coloring-sdl`).
- **Fundamental Cycle Basis & Girth (`jaal.property`)**: Added BFS spanning-forest `cycle-basis` for undirected graphs (yielding exact cyclomatic rank $E - V + C$) and pruned per-vertex BFS `girth` for undirected and directed graphs.

### Changed & Performance
- **Stack-Safe Iterative Dinic (`jaal.flow`)**: Replaced recursive DFS in array-backed Dinic (`dinic-csr-fast` and `dinic-numeric-fast`) with an explicit arc-stack iterative augmentation loop (safe on 100k+ node chains), and fixed generic Dinic current-arc pointers to snapshot remaining neighbors per phase.
- **Linear-Time NMI (`jaal.community`)**: Rewrote `nmi` mutual information to use a single-pass sparse contingency table ($O(n)$) instead of pairwise community set filtering, clamping outputs to `[0.0, 1.0]`.
- **Fail-Fast `Graph` Guards (`jaal.model`)**: Added `graph?` and `ensure-graph!` guards across `jaal.model` (and direct `Graph`-only entry points in `bipartite`, `io.matrix`, and `io.tgf`) so passing a `CSRGraph`, `DAG`, or `MultiGraph` fails fast with a conversion hint instead of silently treating dense CSRs as empty graphs.
- **Shared PRNG Helper (`jaal.internal.rng`)**: Consolidated duplicate seed initialization across community, generator, and approximation namespaces onto `rng/from-opts`.
- **Simple-Cycles Scratch Reuse (`jaal.property`)**: Reused Tarjan scratch arrays across `simple-cycles` iterations to avoid $O(V^2)$ temporary array allocations.

### Fixed
- **CSRGraph Parity**: Fixed `CSRGraph` handling in `jaal.centrality` (`betweenness`, `edge-betweenness`), `jaal.pathfinding` (`widest-path`), `jaal.traversal` (`lexicographical-topological-sort`), `jaal.property` (`planar?`, `planar-embedding`, `kuratowski-witness`), and `jaal.community` (`infomap`), and avoided repeated CSC rebuilds in ancestor `reachability-counts` on non-bidirectional CSR graphs.
- **CSR Validation (`jaal.csr`)**: Validated dense `from-edges` endpoints before `int` coercion (preventing float truncation / JS 32-bit wrap) and rejected mixed numeric/non-numeric edge weights under `:weighted? :auto`.
- **Community Detection (`jaal.community`)**: Honored edge weights in Infomap's stationary distribution, kept the current label on ties in Label Propagation for proper early stopping, validated positive `:min-gain` in Leiden, and threaded PRNG state through Leiden's map refinement phase.
- **Flow & Link Prediction (`jaal.flow`, `jaal.link-prediction`)**: Detected zero-demand negative-cost cycles in `successive-shortest-path`, validated positive `:trials` in `karger-stein`, and validated non-negative `:top-k` in `predict-links`.

## 0.3.0 — 2026-12-10

### Added
- **Compressed Sparse Row Model (`jaal.csr`)**: Added frozen, `.cljc`-portable `CSRGraph` backed by primitive typed arrays (`int[]`/`double[]`/`byte[]` on JVM/Babashka; `Int32Array`/`Float64Array`/`Uint8Array` on ClojureScript), with sorted ascending neighbor slices, optional CSC for O(1) `transpose`, `from-graph`/`from-edges`/`to-graph`, structural value equality (`equiv?`, `=`, `hash`), O(log deg) binary-search edge lookups, and zero-allocation two-pointer `common-neighbors` / `common-neighbor-count`.
- **CSR Zero-Repack Fast Paths**: Added direct primitive-array `CSRGraph` fast paths across six core modules (delivering ~4×–70× speedups over persistent `Graph` on read-heavy workloads):
  - **Centrality (`jaal.centrality`)**: `degree`, `pagerank`, `hits`, `eigenvector`, `katz`, `alpha`, `closeness`, and `harmonic`.
  - **Traversal (`jaal.traversal`)**: `bfs`, `dfs`, `find-path`, `reachable?`, `walk`, `walk-until`, `random-walk`, and Kahn's `topological-sort`.
  - **Pathfinding (`jaal.pathfinding`)**: `dijkstra`, `single-source-distances`, and `shortest-path-unweighted` (with indexed binary heap).
  - **Connectivity (`jaal.connectivity`)**: `connected-components`, `weakly-connected-components`, `connected?`, `tarjan`, `kosaraju`, `condensation`, `bridges-and-articulation-points`, `biconnected-components`, `block-cut-tree`, in-place Batagelj-Zaveršnik `core-numbers` / `k-core` / `degeneracy` / `shell-decomposition`, and `reachability-counts` / `reachability-counts-estimate`.
  - **Flow & Cuts (`jaal.flow`)**: `dinic` / `max-flow`, `edmonds-karp`, `push-relabel`, `s-t-min-cut`, dense primitive-array `stoer-wagner`, `karger-stein`, `gomory-hu-tree`, `min-cut-query`, `successive-shortest-path`, and `network-simplex`.
  - **Community (`jaal.community`)**: Forward-oriented sorted-slice triangle counting & clustering (`triangles-per-node`, `count-triangles`, `clustering-coefficient`, `average-clustering-coefficient`, `transitivity`), `modularity`, `density`, `community-density`, `label-propagation`, `louvain` / `louvain-hierarchical`, and `leiden` / `leiden-hierarchical`.
- **Link Prediction (`jaal.link-prediction`)**: Added 10 local similarity indices (`common-neighbors`, `jaccard`, `adamic-adar`, `resource-allocation`, `preferential-attachment`, `salton`/`cosine`, `sorensen`, `hub-promoted`, `hub-depressed`, `leicht-holme-newman`) plus `score-pairs` and `predict-links` (`:all` and `:two-hop` candidate modes), with zero-allocation two-pointer sorted-slice fast paths on `CSRGraph`.

### Changed & Performance
- **Unified Primitive Array Helpers**: Consolidated duplicate `int[]`/`double[]` typed-array builders in `jaal.centrality`, `jaal.flow.impl.max-flow`, `jaal.flow.min-cost`, and `jaal.property.planarity` onto `jaal.csr`.

## 0.2.0 — 2026-12-09

### Added
- Re-exported `implicit-dijkstra`, `implicit-a-star`, and `implicit-bellman-ford` on the `jaal.pathfinding` facade.
- **Connectivity (`jaal.connectivity`)**: Added `condensation` (SCC condensation `DAG`), `biconnected-components` (iterative Tarjan edge-stack DFS), and `block-cut-tree` (bipartite block-cut forest).
- **Pathfinding (`jaal.pathfinding`)**: Added `all-shortest-paths` (Brandes shortest-path DAG enumeration with `:max-paths` and semiring `:opts`) and `all-simple-paths` (iterative DFS with `:max-depth` and `:max-paths` bounds).
- **DAG Parity (`jaal.dag`)**: Added semiring options (`:zero`, `:add`, `:compare`) to `longest-path`, `shortest-path`, and `single-source-distances`, plus `DAG`-returning `transitive-closure` and `transitive-reduction`.
- **Documentation**: Replaced `ROADMAP.md` with [ALGORITHMS.md](ALGORITHMS.md), added a dedicated `doc/dag-and-multigraph.md` guide, expanded semiring documentation in `doc/pathfinding-and-flow.md`, and linked differential oracle tests (`funcnado/jaal-oracle`).

### Changed & Performance
- **Linear-time Planarity** (`jaal.property.planarity`): Replaced O(V^2) DMP face-splitting with Brandes' iterative O(V) Left-Right planarity testing and combinatorial embedding algorithm (~178× faster on 10×10 grids, stack-safe on 10k+ vertex grids).
- **Network Simplex** (`jaal.flow.min-cost`): Upgraded to block-search pricing, Cunningham's strongly-feasible leaving rule, and incremental Barr–Glover–Klingman spanning-tree and potential updates (~26× faster).
- **Centrality** (`jaal.centrality`): Switched PageRank, HITS, eigenvector, alpha, and Katz centrality to portable CSR typed-array power iteration (~10× faster).
- **Max-Flow** (`jaal.flow`): Added a flat-array numeric fast path to Dinic max-flow (~6.7× faster).
- **MST, Pathfinding & Analysis** (`jaal.mst`, `jaal.pathfinding`, `jaal.connectivity`, `jaal.property`, `jaal.community`): Optimized Kruskal/Prim MST edge extraction and Union-Find, direct transient loop in Dijkstra, and eliminated primitive loop auto-boxing in SCC, bridges, WL hashing, and triangle counting.

### Fixed
- **Brandes Discovery** (`jaal.pathfinding/brandes-discovery`): Skip already-settled vertices (including zero-weight self-loops) when relaxing neighbors so `:predecessors` and `:sigmas` strictly preserve the shortest-path DAG invariant.
- **Network Simplex** (`jaal.flow/network-simplex`): Fixed an early-exit bug on zero-demand graphs that skipped negative-cost circulation cycles.
- **Documentation & Tests**: Fixed generator function names and added cookbook recipe output in `doc/`; eliminated a rare `gen/such-that` retry flake in `flow-pbt-test`.

## 0.1.0 — 2026-12-07

### Added
- **Core Model & Data Structures** (`jaal.core`, `jaal.model`, `jaal.disjoint-set`): Directed and undirected dual-adjacency `Graph` with O(1) transpose, Union-Find Disjoint Set, and internal `.cljc` Pairing Heap, FIFO Queue, HyperLogLog, and deterministic Mulberry32 PRNG.
- **Transforms & Graph Operations** (`jaal.transform`): Mapping, filtering, subgraphs, contraction, quotient graphs, line graphs, union/intersection/difference, Cartesian/tensor products, graph powers, and VF2 structural isomorphism.
- **Traversal & Topological Sort** (`jaal.traversal`, `jaal.traversal.*`): BFS, DFS, foldable traversal, Kahn's and lexicographical topological sorting, and implicit graph search.
- **Pathfinding** (`jaal.pathfinding`, `jaal.pathfinding.*`): Unweighted BFS, Dijkstra, widest path, A*, bidirectional BFS/Dijkstra, Bellman-Ford, Floyd-Warshall, Johnson's all-pairs, Yen's K-shortest paths, Suurballe's edge-disjoint paths, Brandes discovery, binary-lifting LCA, and Chinese Postman.
- **Connectivity & Spanning Trees** (`jaal.connectivity`, `jaal.mst`): Connected/weakly-connected components, Tarjan and Kosaraju SCCs, bridges, articulation points, K-core/shell decomposition, exact and HyperLogLog reachability counts, Kruskal, Prim, Borůvka, maximum spanning tree, Chu-Liu/Edmonds minimum arborescence, and Wilson's uniform spanning tree.
- **Network Flow, Cuts & Matching** (`jaal.flow`, `jaal.matching`): Edmonds-Karp, Dinic, FIFO Push-Relabel, s-t min-cut, Stoer-Wagner, Karger-Stein, Gomory-Hu trees, Successive Shortest Path, Network Simplex, Hopcroft-Karp, Hungarian minimum-weight matching, Edmonds' Blossom, and Gale-Shapley stable matching.
- **Graph Properties** (`jaal.property`, `jaal.property.*`): Trees/forests/arborescences/chordality, cyclicity, bipartiteness, Eulerian circuits/trails, Bron-Kerbosch maximal cliques, greedy/DSATUR/exact vertex coloring, tree decompositions and treewidth bounds, exact DMP planarity testing with combinatorial embeddings and Kuratowski witnesses, and 128-bit Weisfeiler-Lehman hashing.
- **DAG & MultiGraph Models** (`jaal.dag`, `jaal.multi`): Acyclicity-enforced `DAG` with critical path, transitive reduction/closure, ancestors/descendants, and LCA; parallel-edge `MultiGraph` with edge-ID-aware traversal, Eulerian paths, and simple-graph collapsing.
- **Centrality, Health & Approximation** (`jaal.centrality`, `jaal.health`, `jaal.approximate`): Degree, closeness, harmonic, betweenness, PageRank, eigenvector, Katz, and Alpha centrality; diameter, radius, eccentricity, assortativity, density, and degree distribution; 2-approximation vertex cover, metric TSP, and max-cut.
- **Community Detection** (`jaal.community`, `jaal.community.*`): Louvain, Leiden, Label Propagation, Walktrap, Infomap, Girvan-Newman, Clique Percolation, Fluid Communities, local community detection, modularity, NMI, triangle counting, and clustering coefficients.
- **Generators, Grids & Mazes** (`jaal.generator.*`, `jaal.grid`): Classic, Platonic, Petersen, and Tutte graphs; Erdős-Rényi, Barabási-Albert, Watts-Strogatz, SBM, R-MAT, configuration-model, and random-regular graphs; 2D grid builder; 12 maze generation algorithms.
- **Pure Rendering & I/O** (`jaal.render.*`, `jaal.io.*`): Graphviz DOT, Mermaid, ASCII/Unicode mazes and grids; lossless EDN, JSON, GraphML, TGF, edge/adjacency lists, and adjacency matrices.
- **Tooling & Portability**: Verified on JVM Clojure, ClojureScript (Node.js via `clojure -M:cljs-compile`), and Babashka (`bb test:unit`), with a Criterium benchmark suite (`clojure -M:bench`), formatted with `cljfmt`, linted with `clj-kondo` and `splint`, and packaged cleanly via `tools.build`.
