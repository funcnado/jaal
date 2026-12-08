# Properties, Generators, Grids & Pure I/O

## Structural Properties, Planarity & Coloring

`jaal.property` checks structural invariants, coloring, cliques, treewidth, exact planarity, and 128-bit Weisfeiler-Lehman graph hashes:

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

;; 128-bit Weisfeiler-Lehman structural fingerprint
(prop/graph-hash (classic/petersen))
```

## Generators, 2D Grids & Mazes

* `jaal.generator.classic` — complete, cycle, star, wheel, hypercube, Platonic solids, Petersen, Tutte, barbell, lollipop, Turán
* `jaal.generator.random` — Erdős-Rényi (`gnp`, `gnm`), Barabási-Albert, Watts-Strogatz, Stochastic Block Model, R-MAT, random regular, configuration model
* `jaal.grid` — build 2D or toroidal lattice graphs from nested vectors with `:rook` (4-way), `:queen` (8-way), `:bishop`, `:knight`, or custom offsets plus walkability predicates and distance heuristics
* `jaal.generator.maze` — 12 maze algorithms (recursive backtracker, Wilson's, Aldous-Broder, Prim's, Kruskal's, Eller's, Hunt-and-Kill, Growing Tree, Binary Tree, Sidewinder, Recursive Division, Braided)

End-to-end 2D obstacle grid routing with `jaal.grid` + A\* + ASCII rendering:

```clojure
(require '[jaal.grid :as grid]
         '[jaal.pathfinding :as pf]
         '[jaal.render.ascii :as ascii])

(def layout
  [[\S \. \# \.]
   [\. \. \# \.]
   [\# \. \. \E]])

(def gm
  (grid/from-2d layout
                {:topology  :rook
                 :can-move? (grid/avoiding \#)}))

(def start (grid/find-node gm #(= % \S)))
(def goal  (grid/find-node gm #(= % \E)))

(def route
  (pf/a-star (grid/to-graph gm) start goal
             (fn [u v] (grid/manhattan-distance u v (:cols gm)))))
;; => {:nodes [0 4 5 9 10 11], :weight 5}

;; Render a generated maze and its solved path in Unicode box-drawing
(require '[jaal.generator.maze :as maze])
(def m (maze/recursive-backtracker 4 6 {:seed 42}))
(def sol (pf/shortest-path-unweighted (:graph m) 0 23))
(println (ascii/maze->ascii m {:style :unicode :start 0 :goal 23 :path (:nodes sol)}))
```

## Pure Rendering & Serialization I/O

Every renderer and I/O namespace is **100% pure** (`graph ↔ string/data`) with zero file-system side effects, making them directly usable in JVM Clojure, ClojureScript, and Babashka:

* **Renderers:** `jaal.render.dot` (Graphviz DOT), `jaal.render.mermaid` (Mermaid flowcharts), `jaal.render.ascii` (ASCII & Unicode mazes/grids)
* **Formats:** `jaal.io.edn` (lossless native EDN for `Graph`, `DAG`, `MultiGraph`), `jaal.io.json` (D3, Cytoscape, Vis.js, NetworkX data adapters), `jaal.io.graphml`, `jaal.io.tgf`, `jaal.io.list` (edge/adjacency lists), `jaal.io.matrix` (adjacency matrices)

```clojure
(require '[jaal.render.dot :as dot]
         '[jaal.render.mermaid :as mermaid]
         '[jaal.io.edn :as edn-io]
         '[jaal.io.json :as json-io]
         '[jaal.io.graphml :as graphml])

(def g (classic/barbell 6 2))

;; Highlight a path in Graphviz DOT or Mermaid
(dot/to-dot g {:rankdir         "LR"
               :highlight-nodes #{0 5 6 7}
               :highlight-edges #{[0 5] [5 6] [6 7]}})
(mermaid/to-mermaid g {:highlight-nodes #{0 5 6 7}})

;; Lossless EDN round-trip, JSON ecosystem adapters & GraphML
(-> g edn-io/serialize edn-io/parse (= g)) ;; => true
(json-io/to-d3 g)                          ;; {:nodes [...], :links [...]}
(json-io/to-cytoscape g)                   ;; {:elements {:nodes [...], :edges [...]}}
(graphml/serialize g)
```

On the JVM, persisting to disk is a one-liner at your application boundary: `(spit "graph.dot" (dot/to-dot g))`.
