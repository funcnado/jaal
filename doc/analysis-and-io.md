# Properties, Analysis, Communities & Pure I/O

## Structural Properties & Planarity

`jaal.property` checks structural invariants, coloring, cliques, treewidth, exact planarity, and Weisfeiler-Lehman graph hashes:

```clojure
(require '[jaal.generator.classic :as classic]
         '[jaal.property :as prop])

(prop/bipartite? (classic/cube))       ;; => true
(prop/planar? (classic/dodecahedron))  ;; => true
(prop/planar? (classic/petersen))      ;; => false

;; Exact K5 / K3,3 Kuratowski subdivision witness for non-planar graphs
(:type (prop/kuratowski-witness (classic/petersen)))
;; => :k33

;; Exact vertex coloring (DSATUR + branch-and-bound)
(prop/coloring-exact (classic/petersen))
;; => {:chromatic-number 3, :colors {0 1, ...}, :timed-out? false}
```

## Centrality, Health & Community Detection

```clojure
(require '[jaal.centrality :as cent]
         '[jaal.health :as health]
         '[jaal.community :as comm])

(def g (classic/barbell 6 2))

(cent/pagerank g)
(health/diameter g)        ;; => 5
(health/assortativity g)

(def part (comm/leiden g {:seed 42}))
(comm/modularity g part)   ;; => ~0.494
(comm/sizes part)
```

`jaal.community` includes `louvain`, `leiden`, `label-propagation`, `walktrap`, `infomap`, `girvan-newman`, `clique-percolation`, `fluid-communities`, and `local-community`, plus `modularity`, `nmi`, `count-triangles`, `clustering-coefficient`, and `transitivity`.

## Generators, 2D Grids & Mazes

* `jaal.generator.classic` — complete, cycle, star, wheel, hypercube, Platonic solids, Petersen, Tutte, barbell, lollipop, Turán
* `jaal.generator.random` — Erdős-Rényi (`gnp`, `gnm`), Barabási-Albert, Watts-Strogatz, Stochastic Block Model, R-MAT, random regular, configuration model
* `jaal.grid` — build 2D lattice graphs from nested vectors with 4-way, 8-way, or knight neighborhoods
* `jaal.generator.maze` — 12 maze algorithms (recursive backtracker, Wilson's, Aldous-Broder, Prim's, Kruskal's, Eller's, Hunt-and-Kill, Growing Tree, Binary Tree, Sidewinder, Recursive Division, Braided)

## Pure Rendering & Serialization I/O

Every renderer and I/O namespace is **100% pure** (`graph ↔ string/data`) with zero file-system side effects, making them directly usable in JVM Clojure, ClojureScript, and Babashka:

* **Renderers:** `jaal.render.dot` (Graphviz DOT), `jaal.render.mermaid` (Mermaid flowcharts), `jaal.render.ascii` (ASCII & Unicode mazes/grids)
* **Formats:** `jaal.io.edn` (lossless native EDN for `Graph`, `DAG`, `MultiGraph`), `jaal.io.json`, `jaal.io.graphml`, `jaal.io.tgf`, `jaal.io.list` (edge/adjacency lists), `jaal.io.matrix` (adjacency matrices)

```clojure
(require '[jaal.render.dot :as dot]
         '[jaal.io.edn :as edn-io]
         '[jaal.io.graphml :as graphml])

(dot/to-dot g {:rankdir "LR"})
(-> g edn-io/serialize edn-io/parse (= g)) ;; => true
(graphml/serialize g)
```

On the JVM, persisting to disk is a one-liner at your application boundary: `(spit "graph.dot" (dot/to-dot g))`.
