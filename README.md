# Jaal

> **جال** • (*jāl*)
> *noun*
> 1. net, web, network, mesh
> 2. intricate lattice, interlocking pattern

A comprehensive, pure-functional graph algorithm library for Clojure and ClojureScript (`.cljc`), inspired by [YogEx](https://github.com/code-shoily/yog_ex).

## Design Goals

* **Zero runtime dependencies** — pure persistent data structures, portable across JVM Clojure, ClojureScript, and Babashka.
* **Data-first, REPL-friendly API** — dual adjacency indexing (`out-edges` + `in-edges`) for O(1) transpose and fast bidirectional traversal, designed for `->` threading.
* **Comprehensive algorithms** — pathfinding, network flow, centrality, community detection, connectivity, DAG routines, graph generators, and visualization (Mermaid, DOT, ASCII/Unicode).

## Quick Start

```clojure
(require '[jaal.core :as jaal])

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

(jaal/successor-ids g :start)
;; => (:mid :end)

(jaal/transpose g)
;; O(1) reversed graph
```

## Development

```bash
# Run all tests (unit + property-based)
clojure -M:test

# Run only unit tests or only property tests
clojure -M:test --focus :unit
clojure -M:test --focus :pbt

# Check / fix formatting
clojure -M:format check
clojure -M:format fix

# Start REPL with dev tools (Portal, Criterium)
clj -M:dev

# Build JAR
clojure -T:build jar
```

## Roadmap

- [x] Core graph model (directed/undirected, dual adjacency maps, O(1) transpose)
- [ ] Traversal & Pathfinding (BFS, DFS, Dijkstra, A*, Bellman-Ford, Floyd-Warshall, Johnson's, implicit search)
- [ ] Connectivity & Structure (Tarjan/Kosaraju SCCs, bridges, articulation points, K-core, MST, HyperLogLog reachability)
- [ ] Graph Operations (union, intersection, difference, Cartesian product, power, isomorphism)
- [ ] DAG & MultiGraph models (acyclicity-enforced DAG + critical path, parallel-edge MultiGraph)
- [ ] Network Flow & Matching (Edmonds-Karp, Dinic, Push-Relabel, Network Simplex, Stoer-Wagner, Gale-Shapley)
- [ ] Network Analysis & Community Detection (PageRank, centrality, Louvain, Leiden, Infomap, Walktrap)
- [ ] Generators, Mazes & Layouts (classic/SBM/R-MAT generators, maze generation, 2D spring/Barnes-Hut/Tutte/shell layouts)
- [ ] I/O, Visualization & Interop (Mermaid, DOT, ASCII/Unicode, GraphML/JSON/TGF/Pajek, optional Loom/Ubergraph interop)

## License

Copyright © 2026 funcnado. Distributed under the [MIT License](LICENSE).
