# Jaal

[![Clojars Project](https://img.shields.io/clojars/v/io.github.funcnado/jaal.svg)](https://clojars.org/io.github.funcnado/jaal)
[![cljdoc badge](https://cljdoc.org/badge/io.github.funcnado/jaal)](https://cljdoc.org/d/io.github.funcnado/jaal)
[![Tests](https://github.com/funcnado/jaal/actions/workflows/test.yml/badge.svg)](https://github.com/funcnado/jaal/actions/workflows/test.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

> **جال** • (*jāl*)
> *noun*
> 1. net, web, network, mesh
> 2. intricate lattice, interlocking pattern

A comprehensive, pure-functional graph and network analysis library for **Clojure**, **ClojureScript**, and **Babashka** (`.cljc`), inspired by [YogEx](https://github.com/code-shoily/yog_ex).

## Design Goals

* **Zero runtime dependencies** — pure persistent data structures across **79 `.cljc` namespaces**, verified on JVM Clojure, ClojureScript (Node.js), and Babashka.
* **Data-first, REPL-friendly API** — dual adjacency indexing (`:out-edges` + `:in-edges`) for O(1) transpose and fast bidirectional traversal, designed for `->` threading.
* **Pure rendering & I/O** — every serializer, parser, and renderer operates strictly on pure strings and Clojure data (`graph ↔ string/data`) with no baked-in file I/O, keeping all namespaces portable.
* **Battle-tested** — unit and property-based (`test.check`) tests across every algorithm category.

## Installation

Add Jaal to your `deps.edn` from Clojars:

```clojure
{:deps
 {io.github.funcnado/jaal {:mvn/version "0.1.0"}}}
```

Or pull a specific tag / commit directly from GitHub:

```clojure
{:deps
 {io.github.funcnado/jaal {:git/url "https://github.com/funcnado/jaal"
                           :git/tag "v0.1.0"
                           :git/sha "<git-sha>"}}}
```

## Documentation & Guides

Full API docs and guides are published on [cljdoc](https://cljdoc.org/d/io.github.funcnado/jaal):

* [Graph Basics, Models & Transforms](doc/getting-started.md)
* [Traversal, Connectivity & Spanning Trees](doc/traversal-and-connectivity.md)
* [Pathfinding, Custom Weights, Flow & Matching](doc/pathfinding-and-flow.md)
* [Centrality, Health, Communities & Approximation](doc/centrality-and-communities.md)
* [Properties, Generators, Grids & Pure I/O](doc/properties-and-io.md)
* [Cookbook & End-to-End Recipes](doc/cookbook.md)
* [Portability & Performance](doc/portability-and-performance.md)

## Quick Start

### Building Graphs & Finding Paths

```clojure
(require '[jaal.core :as jaal]
         '[jaal.pathfinding :as pf])

(def g
  (-> (jaal/directed)
      (jaal/add-node :start {:label "Start"})
      (jaal/add-node :mid {:label "Middle"})
      (jaal/add-node :end {:label "End"})
      (jaal/add-edges [[:start :mid 5]
                       [:mid :end 3]
                       [:start :end 10]])))

(jaal/neighbors g :start)
;; => {:mid 5, :end 10}

(jaal/transpose g)
;; O(1) reversed graph

(pf/dijkstra g :start :end)
;; => {:nodes [:start :mid :end], :weight 8}
```

### Properties, Planarity & Community Detection

```clojure
(require '[jaal.generator.classic :as classic]
         '[jaal.property :as prop]
         '[jaal.community :as comm])

(prop/planar? (classic/complete 4))
;; => true

(prop/planar? (classic/complete 5))
;; => false

(:type (prop/kuratowski-witness (classic/petersen)))
;; => :k33

(def barbell (classic/barbell 6 2))
(def partition (comm/leiden barbell {:seed 42}))
(comm/modularity barbell partition)
;; => ~0.494
```

### Mazes, Grids & Pure Rendering / I/O

```clojure
(require '[jaal.generator.maze :as maze]
         '[jaal.render.ascii :as ascii]
         '[jaal.render.mermaid :as mermaid]
         '[jaal.io.edn :as edn-io])

(def m (maze/recursive-backtracker 4 6 {:seed 42}))
(println (ascii/maze->ascii m))

(mermaid/to-mermaid g)
;; => "graph TD\n..."

(-> g edn-io/serialize edn-io/parse (= g))
;; => true
```

## Module Overview

All **13 core categories (117 / 117 items)** are implemented. See [ROADMAP.md](ROADMAP.md) for the full algorithm checklist.

| Category | Key Namespaces | Highlights |
| :--- | :--- | :--- |
| **Core Model & Structures** | `jaal.core`, `jaal.model`, `jaal.disjoint-set` | Dual-adjacency `Graph`, O(1) `transpose`, Union-Find Disjoint Set, internal Pairing Heap, HyperLogLog, deterministic Mulberry32 RNG |
| **Transforms & Operations** | `jaal.transform` | Map/filter/merge, subgraph, contract, quotient, line graph, union/intersection/difference, Cartesian/tensor products, VF2 isomorphism |
| **Traversal** | `jaal.traversal`, `jaal.traversal.*` | BFS, DFS, foldable traversal, topological sort (Kahn & lexicographical), implicit search |
| **Pathfinding** | `jaal.pathfinding`, `jaal.pathfinding.*` | Dijkstra, A*, bidirectional, Bellman-Ford, Floyd-Warshall, Johnson, Yen's K-shortest, Suurballe, Brandes, LCA, Chinese Postman |
| **Connectivity & MST** | `jaal.connectivity`, `jaal.mst` | Tarjan/Kosaraju SCCs, bridges, articulation points, K-core, Kruskal, Prim, Boruvka, Chu-Liu/Edmonds, HyperLogLog reachability |
| **Flow, Cuts & Matching** | `jaal.flow`, `jaal.matching` | Edmonds-Karp, Dinic, Push-Relabel, Stoer-Wagner, Karger-Stein, Successive Shortest Path, Network Simplex, Hopcroft-Karp, Hungarian, Blossom, Gale-Shapley |
| **Graph Properties** | `jaal.property`, `jaal.property.*` | Bipartite, Eulerian, Bron-Kerbosch cliques, DSATUR/exact coloring, treewidth, exact O(V) Left-Right planarity + Kuratowski witnesses, 128-bit WL hashing |
| **DAG & MultiGraph** | `jaal.dag`, `jaal.multi` | Acyclicity-enforced `DAG` (critical path, transitive reduction/closure, LCA), parallel-edge `MultiGraph` |
| **Centrality, Health & Approx** | `jaal.centrality`, `jaal.health`, `jaal.approximate` | PageRank, betweenness, closeness, harmonic, eigenvector, Katz, Alpha, diameter/assortativity, 2-approx vertex cover/TSP/max-cut |
| **Community Detection** | `jaal.community`, `jaal.community.*` | Louvain, Leiden, Label Propagation, Walktrap, Infomap, Girvan-Newman, Clique Percolation, Fluid, Local (PPR), Modularity & NMI |
| **Generators, Grids & Mazes** | `jaal.generator.*`, `jaal.grid` | Classic/Platonic/Petersen/Tutte, Erdős-Rényi, Barabási-Albert, Watts-Strogatz, SBM, R-MAT, 12 maze generators, 2D grid builder |
| **Pure Rendering & I/O** | `jaal.render.*`, `jaal.io.*` | Graphviz DOT, Mermaid, ASCII/Unicode grids, EDN, JSON, GraphML, TGF, edge/adjacency lists, adjacency matrices |

> **Note on 2D Layouts & SVG Rendering:** Spatial layout engines and visual rendering (Category 14 in `ROADMAP.md`) are intentionally kept out of core `jaal` for a future spin-off package (`jaal-viz`).

## Development

```bash
# Run all tests on JVM Clojure (unit + property-based)
clojure -M:test

# Run only unit tests or only property tests
clojure -M:test --focus :unit
clojure -M:test --focus :pbt

# Run unit tests on Babashka
bb test:unit

# Compile & run unit tests on ClojureScript (requires Node.js)
clojure -M:cljs-compile && node target/cljs-test/main.js

# Run Criterium performance benchmarks (optionally pass filter substrings)
clojure -M:bench

# Check / fix formatting
clojure -M:format check
clojure -M:format fix

# Static analysis & idiomatic style linting
clojure -M:lint
clojure -M:splint

# Generate test coverage report
clojure -M:coverage

# Start REPL with dev tools (Portal, Criterium)
clj -M:dev

# Build JAR / deploy to Clojars
clojure -T:build jar
CLOJARS_USERNAME=funcnado CLOJARS_PASSWORD=<deploy-token> clojure -T:build deploy
```

## License

Copyright © 2026 funcnado. Distributed under the [MIT License](LICENSE).
