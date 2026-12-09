# DAGs & MultiGraphs

While `jaal.core` / `jaal.model` covers standard simple directed and undirected graphs, Jaal ships two specialized concrete models with explicit, predictable conversions back to `Graph`:

| Model | Namespace | Key Guarantee / Capability | Convert to `Graph` |
| :--- | :--- | :--- | :--- |
| **`Graph`** | `jaal.core`, `jaal.model` | Simple directed/undirected dual-adjacency graph | — |
| **`DAG`** | `jaal.dag` | Acyclicity enforced on every edge insertion; O(V + E) DP algorithms | `dag/to-graph` — O(1) unwrap |
| **`MultiGraph`** | `jaal.multi` | Edge-ID indexed parallel edges; edge-aware traversal & Eulerian trails | `multi/to-graph*` — O(V + E) collapse |

---

## Enforced `DAG` (`jaal.dag`)

When acyclicity is a domain invariant—build pipelines, task schedulers, package dependencies, dataflow graphs—use `jaal.dag`. Every `DAG` wraps a directed `Graph` and rejects any edge that would introduce a cycle (including self-loops).

### Construction & Cycle Enforcement

Fallible constructors and edge-insertion functions come in two flavors:
* **Non-bang (`from-graph`, `from-edges`, `add-edge`, `add-edges`)** — return `nil` if a cycle would be created.
* **Bang (`from-graph!`, `from-edges!`, `add-edge!`, `add-edges!`)** — throw `ex-info` with `{:reason :cycle-detected ...}`.

`add-node`, `remove-node`, and `remove-edge` can never create a cycle and are always infallible.

```clojure
(require '[jaal.dag :as dag])

(def pipeline
  (-> (dag/new-dag)
      (dag/add-edges! [[:parse :typecheck 3]
                       [:typecheck :codegen 5]
                       [:parse :lint 2]
                       [:lint :package 4]
                       [:codegen :package 1]])))

;; Cycle check on insertion: returns nil (or throws with add-edge!)
(dag/add-edge pipeline :package :parse 1)
;; => nil

;; Unwrap to a plain directed Graph in O(1) for any jaal.* algorithm
(dag/to-graph pipeline)
```

### Linear-Time DAG Algorithms

Because a `DAG` is guaranteed acyclic, scheduling, path optimization (even with **negative edge weights**), path counting, and ancestry queries all run in **O(V + E)** time:

```clojure
;; Topological order & parallel execution layers
(dag/topological-sort pipeline)
;; => [:parse :typecheck :lint :codegen :package]

(dag/topological-generations pipeline)
;; => [[:parse] [:typecheck :lint] [:codegen] [:package]]

;; Critical (longest) path and shortest path via topological DP
(dag/longest-path pipeline)
;; => {:nodes [:parse :typecheck :codegen :package], :weight 9}

(dag/shortest-path pipeline :parse :package)
;; => {:nodes [:parse :lint :package], :weight 6}

;; Structural queries
(dag/sources pipeline) ;; => [:parse]
(dag/sinks pipeline)   ;; => [:package]

(dag/path-count pipeline :parse :package)
;; => 2

(dag/ancestors pipeline :codegen)
;; => #{:parse :typecheck :codegen}

(dag/descendants pipeline :typecheck)
;; => #{:typecheck :codegen :package}

;; All lowest common ancestors (a DAG can have more than one)
(dag/lowest-common-ancestors pipeline :codegen :lint)
;; => #{:parse}
```

Other functions in `jaal.dag` include:
* `single-source-distances` (supports negative weights) and `longest-path` with explicit `[dag from to]` endpoints.
* **Custom weight algebras (semiring options):** `shortest-path`, `longest-path`, and `single-source-distances` all accept optional `{:zero :add :compare}` maps just like `jaal.pathfinding`.
* **DAG-preserving transitive operations:** `dag/transitive-closure` and `dag/transitive-reduction` return new `DAG` values directly without needing a `to-graph` / `from-graph!` round-trip.
* Standard O(1)/O(deg) graph queries (`order`, `edge-count`, `successors`, `predecessors`, `in-degree`, `out-degree`).

---

## Parallel-Edge `MultiGraph` (`jaal.multi`)

Standard `Graph` stores at most one edge per ordered pair `(u, v)`. When two nodes can share multiple distinct edges—airline routes, redundant network links, transit lines, multi-relation knowledge graphs, or bridges—use `jaal.multi`.

### Edge-ID Indexing & Queries

Every physical edge receives a unique sequential integer `edge-id` starting at `0`. This keeps `edge`, `edge-data`, `has-edge?`, and `remove-edge` **O(1)** and lets you inspect or delete a single edge without affecting its parallel siblings:

```clojure
(require '[jaal.multi :as multi])

(def flights
  (-> (multi/directed)
      (multi/add-edges [[:nyc :lon {:airline :ba :price 520}]
                        [:nyc :lon {:airline :vs :price 480}]
                        [:lon :par {:airline :af :price 140}]])))

(multi/edge-count flights)            ;; => 3
(multi/edge-count flights :nyc :lon)  ;; => 2

(multi/edges-between flights :nyc :lon)
;; => [{:id 0, :from :nyc, :to :lon, :data {:airline :ba, :price 520}}
;;     {:id 1, :from :nyc, :to :lon, :data {:airline :vs, :price 480}}]

;; add-edge returns [updated-mg edge-id]
(let [[flights' eid] (multi/add-edge flights :nyc :lon {:airline :ua :price 510})]
  [eid (multi/edge-data flights' eid)])
;; => [3 {:airline :ua, :price 510}]

;; Remove a single parallel edge by ID (leaves edge 1 intact)
(multi/edge-count (multi/remove-edge flights 0) :nyc :lon)
;; => 1
```

Neighbor queries (`multi/successors`, `multi/predecessors`) return vectors of `{:node dst :edge-id eid :data d}` sorted by `:edge-id`.

### Edge-ID–Aware Traversal

`multi/bfs`, `multi/dfs`, and `multi/fold-walk` track physical edge IDs in addition to visited nodes. In `multi/fold-walk`, the folder receives `(fn [acc node-id {:keys [depth parent edge-id edge-data]}])` and visits each physical edge at most once—so parallel edges between the same endpoints are each delivered with their distinct `:edge-id` and `:edge-data`:

```clojure
(multi/fold-walk
 flights :nyc []
 (fn [acc node {:keys [edge-id edge-data]}]
   [:continue (if edge-id
                (conj acc [edge-id node (:airline edge-data)])
                acc)]))
;; => [[0 :lon :ba] [1 :lon :vs] [2 :par :af]]
```

Pass `{:order :dfs}` (default `:bfs`) to switch traversal order; return `:stop` to prune successors of the current visit or `:halt` to stop immediately.

### Eulerian Paths & Circuits

`multi/has-eulerian-circuit?`, `multi/has-eulerian-path?`, `multi/eulerian-circuit`, and `multi/eulerian-path` implement iterative Hierholzer's algorithm over physical edge IDs, returning a vector of `edge-id`s in traversal order (or `nil` if none exists):

```clojure
;; The Seven Bridges of Königsberg (4 odd-degree landmasses -> impossible)
(def konigsberg
  (multi/from-edges :undirected
                    [[:a :b :bridge-1] [:a :b :bridge-2]
                     [:a :c :bridge-3] [:a :c :bridge-4]
                     [:a :d :bridge-5] [:b :d :bridge-6]
                     [:c :d :bridge-7]]))

(multi/has-eulerian-path? konigsberg)
;; => false

;; Adding one bridge between :b and :c leaves only 2 odd-degree vertices
(let [[with-new-bridge _] (multi/add-edge konigsberg :b :c :bridge-8)]
  [(multi/has-eulerian-path? with-new-bridge)
   (count (multi/eulerian-path with-new-bridge))])
;; => [true 8]
```

### Parallel-Edge Cycle Checks & Topological Sort

`multi/cyclic?`, `multi/acyclic?`, and `multi/topological-sort` respect multigraph cycle semantics:

* **Undirected `MultiGraph`:** two parallel edges between `{u, v}` form a **2-cycle** (`(multi/cyclic? mg)` is `true`).
* **Directed `MultiGraph`:** multiple parallel edges in the **same direction** `u -> v` do **not** form a cycle (`(multi/acyclic? mg)` is `true` and `(multi/topological-sort mg)` succeeds), whereas opposite-direction edges `u -> v` and `v -> u` or self-loops do form a cycle.

### Collapsing to Simple `Graph`

To run any simple-graph algorithm (`jaal.pathfinding`, `jaal.flow`, `jaal.mst`, `jaal.centrality`, `jaal.community`), collapse parallel edges explicitly using one of four helpers:

| Function | Merge Strategy | Typical Use Case |
| :--- | :--- | :--- |
| `(multi/to-graph mg)` | Keep earliest edge (lowest `edge-id`) | Unweighted topology / structural checks |
| `(multi/to-graph mg combine-fn)` | Fold parallel edges via `(combine-fn acc new)` | Rich map/domain payloads |
| `(multi/to-graph-min mg)` | Minimum edge weight (`min`) | Shortest paths (`jaal.pathfinding/dijkstra`), MST |
| `(multi/to-graph-max mg)` | Maximum edge weight (`max`) | Widest / maximum-bottleneck paths |
| `(multi/to-graph-sum mg)` | Sum of weights (`+` or custom `add-fn`) | Aggregate bandwidth / max flow (`jaal.flow`) |

```clojure
(require '[jaal.pathfinding :as pf]
         '[jaal.transform :as tx])

;; Collapse parallel flight routes by cheapest fare, then run Dijkstra
(def cheapest-graph
  (-> flights
      (multi/to-graph (fn [a b] (if (< (:price a) (:price b)) a b)))
      (tx/map-edges :price)))

(pf/dijkstra cheapest-graph :nyc :par)
;; => {:nodes [:nyc :lon :par], :weight 620}
```

---

## Rendering & Lossless Serialization

Both `DAG` and `MultiGraph` are first-class citizens in Jaal's pure renderers and EDN codec:

* **Visual export:** `jaal.render.dot/to-dot`, `jaal.render.mermaid/to-mermaid`, and `jaal.render.ascii/graph->ascii` accept `Graph`, `DAG`, and `MultiGraph` directly (preserving parallel edges for multigraphs).
* **Lossless round-trip I/O:** `jaal.io.edn/serialize` and `jaal.io.edn/parse` preserve the exact model type (`DAG` vs `MultiGraph` vs `Graph`), edge IDs, and arbitrary Clojure node/edge data.
