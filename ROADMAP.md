# Jaal Roadmap

Planned additions beyond **v0.2.0**, benchmarked against **JGraphT 1.5** (`org.jgrapht.alg.*`) as the algorithmic yardstick while keeping Jaal zero-dependency, pure-functional, and `.cljc`-portable across JVM Clojure, ClojureScript, and Babashka.

Items are ordered roughly from **easiest / highest immediate relevance** at the top to **heavier / more intricate** algorithms at the bottom so work can be picked flexibly based on priority and time.

For everything already implemented, see the [Algorithm Catalog](ALGORITHMS.md) and [CHANGELOG.md](CHANGELOG.md).

> **Status Legend:** `Planned` · `In Progress` · `Done`  
> **\*Est. Version:** Estimated target release — subject to change as items are picked up.

| Algorithm | Description | Est. Version\* | Status |
| :--- | :--- | :---: | :---: |
| **Compressed Sparse Row Model (`jaal.csr`)** | Frozen, `.cljc`-portable `CSRGraph` (`int[]`/`double[]` & JS typed arrays) with sorted neighbor slices, optional CSC for $O(1)$ `transpose`, `from-graph`/`from-edges`/`to-graph`, structural value equality, unified centrality CSR core, and zero-repack fast paths for centrality, traversal (`bfs`/`dfs`/`find-path`/`topological-sort`), and Dijkstra | `v0.3.0` | Done |
| **Graph Center, Periphery & $K$-Center** | Exact center, periphery, and pseudo-periphery (`GraphMeasurer`), Gonzalez's 2-approx metric $k$-center facility location (`GonHeuristic`), and teleportation-vector Personalized PageRank | `v0.3.0` | Planned |
| **Link Prediction Suite** | `jaal.link-prediction`: Common Neighbors, Jaccard, Adamic-Adar, Resource Allocation, Preferential Attachment, Salton/Cosine, Sørensen, Hub Promoted/Depressed, and Leicht-Holme-Newman (`org.jgrapht.alg.linkprediction`), accelerated via `jaal.csr` | `v0.3.0` | Planned |
| **Chordal Exact Algorithms & SDL Coloring** | Linear-time exact coloring (`ChordalGraphColoring`), maximum independent set (`ChordalGraphIndependentSetFinder`), and maximum clique via existing PEO, plus Smallest-Degree-Last (SDL) greedy coloring | `v0.3.0` | Planned |
| **Fundamental Cycle Basis & Girth** | Paton / Stack-BFS fundamental cycle basis for undirected graphs (`PatonCycleBase`, `StackBFSFundamentalCycleBasis`) and shortest cycle / girth computation | `v0.3.0` | Planned |
| **Elementary Simple Cycles (Johnson's)** | Enumerate all simple directed cycles in $O((V + E)(C + 1))$ with `:max-cycles` bound (`JohnsonSimpleCycles`), plus negative-cycle witness extraction in Bellman-Ford | `v0.3.0` | Planned |
| **Weighted & Exact Vertex Cover** | Bar-Yehuda–Even and Clarkson weighted 2-approximations, greedy vertex cover, and recursive branch-and-bound exact minimum vertex cover (`org.jgrapht.alg.vertexcover`) | `v0.3.0` | Planned |
| **Euler-Tour RMQ & Tarjan Offline LCA** | $O(1)$ tree LCA queries via Euler tour + sparse table RMQ (`EulerTourRMQLCA`) and batch offline Tarjan LCA (`TarjanLCAFinder`) | `v0.3.0` | Planned |
| **Fast Matching Approximations** | Greedy maximum cardinality, greedy weighted (1/2-approx), and Path-Growing 1/2-approx weighted matching (`org.jgrapht.alg.matching`) | `v0.4.0` | Planned |
| **Maximum Density Subgraph** | Goldberg's exact flow-based densest subgraph (`GoldbergMaximumDensitySubgraphAlgorithm`) and Charikar's linear-time 2-approx peeling | `v0.4.0` | Planned |
| **Multiplicative Spanners, Steiner Tree & Capacitated MST** | Althöfer $(2k-1)$-spanner (`GreedyMultiplicativeSpanner`), Kou–Markowsky–Berman 2-approx Steiner tree (`org.jgrapht.alg.steiner`), and Esau-Williams capacitated MST (`org.jgrapht.alg.spanning`) | `v0.4.0` | Planned |
| **Flow & Cycle Extensions** | Circulation with edge lower/upper bounds, Karp's minimum mean-weight cycle, and minimum feedback arc set heuristic | `v0.6.0` | Planned |
| **AHU Tree & Forest Isomorphism** | $O(V \log V)$ canonical rooted and unrooted tree/forest isomorphism returning vertex mappings (`AHURootedTreeIsomorphismInspector`, `AHUUnrootedTreeIsomorphismInspector`) | `v0.5.0` | Planned |
| **Bhandari $K$ Disjoint Shortest Paths** | $k$ edge-disjoint and vertex-disjoint minimum-weight paths supporting negative weights (`BhandariKDisjointShortestPaths`), generalizing Suurballe from $k=2$ | `v0.5.0` | Planned |
| **Graph Partitioning & $K$-Truss** | Kernighan-Lin / Fiduccia-Mattheyses min-cut bisection, $k$-spanning-tree clustering (`KSpanningTreeClustering`), and $k$-truss cohesive subgraph decomposition | `v0.6.0` | Planned |
| **Zhang-Shasha Tree Edit Distance** | Exact dynamic programming edit distance between labeled ordered rooted trees (`ZhangShashaTreeEditDistance`) | `v0.5.0` | Planned |
| **Martins' Multi-Objective Shortest Paths** | Pareto-optimal shortest paths over vector edge weights such as cost vs. latency (`MartinShortestPath`) | `v0.5.0` | Planned |
| **CSR Fast-Path Expansion** | Extend `CSRGraph` zero-repack fast paths across `jaal.connectivity`, `jaal.flow`, and `jaal.community` (unifying remaining flat-array packers with `jaal.csr`) | `v0.6.0` | Planned |
| **Pure 2D Graph Layouts** | Zero-dep coordinate layouts (`{node [x y]}`): Circular, Bipartite, Fruchterman-Reingold force-directed, and Layered/Sugiyama (`org.jgrapht.alg.drawing`) | `v0.6.0` | Planned |
| **VF2 Graph & Subgraph Isomorphism** | Full VF2 returning lazy vertex mappings for graph isomorphism and induced/monomorphic subgraph matching with custom node/edge predicates (`VF2GraphIsomorphismInspector`, `VF2SubgraphIsomorphismInspector`) | `v0.5.0` | Planned |
| **Eppstein $K$-Shortest Walks & Bidirectional A\* / ALT** | $O(E + V \log V + k \log k)$ Eppstein $k$-shortest walks (`EppsteinKShortestPath`), Bidirectional A\*, and ALT landmark admissible heuristics (`ALTAdmissibleHeuristic`) | `v0.5.0` | Planned |
| **Structural Decompositions** | Clique Minimal Separator Decomposition (MCS-M+), Heavy-Path / Heavy-Light Decomposition (`HeavyPathDecomposition`), Dulmage-Mendelsohn bipartite decomposition (`DulmageMendelsohnDecomposition`), Ear Decomposition, and Lengauer-Tarjan Dominator Tree | `v0.5.0` | Planned |
| **Traveling Salesperson Problem (TSP) Suite** | Held-Karp exact DP, Christofides 1.5-approx metric TSP (backed by Weighted Blossom), 2-approx MST tour, Nearest-Neighbor / Greedy / Insertion heuristics, and 2-Opt local search (`org.jgrapht.alg.tour`) | `v0.4.0` | Planned |
| **Contraction Hierarchies (CH)** | Shortcut precomputation + fast bidirectional CH point-to-point and many-to-many shortest-path queries (`ContractionHierarchyPrecomputation`, `CHManyToManyShortestPaths`) | `v0.6.0` | Planned |
| **General Weighted Matching (Blossom V)** | Maximum/minimum-weight matching on general non-bipartite graphs (`org.jgrapht.alg.matching.blossom.v5`), also lifting the small-$k$ limit in `chinese-postman` | `v0.4.0` | Planned |

---

## Intentionally Out of Roadmap

To keep core Jaal focused and portable, the following JGraphT areas are intentionally not scheduled here:

* **Redundant or ultra-niche algorithm variants** — older cycle enumerators (`Tiernan`, `Tarjan`, `SzwarcfiterLauer`, `HawickJames`), `BergeGraphInspector`, `BoykovKolmogorovMaximumFlow`, `TransitNodeRouting`, and BigDecimal `ApBetweennessCentrality`.
* **JVM-only concurrent algorithms & OOP wrappers** — parallel `DeltaSteppingShortestPath`, mutable graph views (`AsSubgraph`, `ConcurrentGraph`), and Java ecosystem adapters (`jgrapht-opt`, `jgrapht-ext`).
* **Additional I/O codecs** — formats beyond Jaal's existing pure codecs (e.g., `DIMACS`, `GML`, `LEDA`, `Graph6`/`Sparse6`, `DOT` parsing, SNAP datasets) will be added ad-hoc if needed rather than tracked on the release roadmap.
