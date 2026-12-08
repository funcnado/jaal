# Changelog

All notable changes to Jaal will be documented in this file.

## Unreleased

### Added
- Re-exported `implicit-dijkstra`, `implicit-a-star`, and `implicit-bellman-ford` on the `jaal.pathfinding` facade.

### Changed & Performance
- **Linear-time Planarity** (`jaal.property.planarity`): Replaced O(V^2) DMP face-splitting with Brandes' iterative O(V) Left-Right planarity testing and combinatorial embedding algorithm (~178× faster on 10×10 grids, stack-safe on 10k+ vertex grids).
- **Network Simplex** (`jaal.flow.min-cost`): Upgraded to block-search pricing, Cunningham's strongly-feasible leaving rule, and incremental Barr–Glover–Klingman spanning-tree and potential updates (~26× faster).
- **Centrality** (`jaal.centrality`): Switched PageRank, HITS, eigenvector, alpha, and Katz centrality to portable CSR typed-array power iteration (~10× faster).
- **Max-Flow** (`jaal.flow`): Added a flat-array numeric fast path to Dinic max-flow (~6.7× faster).
- **MST, Pathfinding & Analysis** (`jaal.mst`, `jaal.pathfinding`, `jaal.connectivity`, `jaal.property`, `jaal.community`): Optimized Kruskal/Prim MST edge extraction and Union-Find, direct transient loop in Dijkstra, and eliminated primitive loop auto-boxing in SCC, bridges, WL hashing, and triangle counting.

### Fixed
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
