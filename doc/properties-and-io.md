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

| Namespace | Highlights |
| :--- | :--- |
| `jaal.generator.classic` | `complete`, `cycle-graph`, `path`, `star`, `wheel`, `hypercube`, `grid-2d`, Platonic solids (`tetrahedron`, `cube`, `octahedron`, `dodecahedron`, `icosahedron`), `petersen`, `tutte`, `barbell`, `lollipop`, `turan` |
| `jaal.generator.random` | `erdos-renyi-gnp`, `erdos-renyi-gnm`, `barabasi-albert`, `watts-strogatz`, `sbm`, `dcsbm`, `hsbm`, `rmat`, `kronecker`, `random-regular`, `configuration-model`, `geometric`, `geometric-nd`, `waxman` |
| `jaal.grid` | 2D & toroidal lattices via `from-2d` with `:rook`, `:queen`, `:bishop`, `:knight`, or custom offsets; walkability predicates (`avoiding`, `walkable`, `including`); Manhattan/Chebyshev/Octile & toroidal heuristics |
| `jaal.generator.maze` | 12 spanning-tree maze generators: `binary-tree`, `sidewinder`, `recursive-backtracker`, `hunt-and-kill`, `aldous-broder`, `wilson`, `kruskal`, `prim-simplified`, `prim-true`, `ellers`, `growing-tree`, `recursive-division` |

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

| Namespace | Direction | Models Supported | Notes |
| :--- | :--- | :--- | :--- |
| `jaal.render.dot` | Export (`to-dot`) | `Graph`, `DAG`, `MultiGraph` | Highlight nodes/edges, cluster `:subgraphs`, custom attrs |
| `jaal.render.mermaid` | Export (`to-mermaid`) | `Graph`, `DAG`, `MultiGraph` | Direction, node shapes, highlights, `:subgraphs` |
| `jaal.render.ascii` | Export (`maze->ascii`, `grid->ascii`, `graph->ascii`) | Mazes, grids, `Graph`, `DAG`, `MultiGraph` | `:ascii` and `:unicode` box-drawing, solution `:path` |
| `jaal.io.edn` | Round-trip (`serialize` / `parse`, `to-data` / `from-data`) | `Graph`, `DAG`, `MultiGraph` | **Lossless** native Clojure values & node/edge payloads |
| `jaal.io.json` | Round-trip (`to-d3`, `to-cytoscape`, `to-vis`, `to-networkx` + `from-*`) | `Graph` | Pure Clojure maps ready for `jsonista`, `charred`, or `js/JSON` |
| `jaal.io.graphml` | Round-trip (`serialize` / `parse`) | `Graph` | Pure `.cljc` GraphML 1.0 XML |
| `jaal.io.tgf` | Round-trip (`serialize` / `parse`) | `Graph` | Trivial Graph Format |
| `jaal.io.list` | Round-trip (edge & adjacency lists) | `Graph` | Compact tuple & map formats |
| `jaal.io.matrix` | Round-trip (`to-matrix` / `from-matrix`, `serialize` / `parse`) | `Graph` | Dense 2D vector matrix & CSV/delimited text |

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
