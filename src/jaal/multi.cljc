(ns jaal.multi
  "Unified entry point for `MultiGraph` construction, queries, edge-ID-aware
   traversals, Eulerian trails, parallel-edge-aware cycle checks, topological
   sorting, and collapsing to simple `jaal.model/Graph`."
  (:require [jaal.multi.eulerian :as eulerian]
            [jaal.multi.model :as m]
            [jaal.multi.traversal :as traversal]
            [jaal.property.cyclicity :as cyc]
            [jaal.traversal.sort :as tsort]))

;; Model & Predicates
(def ^{:arglists '([x])} multigraph?
  "Returns `true` if `x` is a `MultiGraph`."
  m/multigraph?)

(def ^{:arglists '([kind])} new-graph
  "Creates a new empty `MultiGraph` of `kind` (`:directed` or `:undirected`). O(1)."
  m/new-graph)

(def ^{:arglists '([])} directed
  "Creates a new empty directed `MultiGraph`. O(1)."
  m/directed)

(def ^{:arglists '([])} undirected
  "Creates a new empty undirected `MultiGraph`. O(1)."
  m/undirected)

(def ^{:arglists '([mg])} kind
  "Returns `:directed` or `:undirected`."
  m/kind)

(def ^{:arglists '([mg])} directed?
  "Returns `true` if `mg` is a directed `MultiGraph`."
  m/directed?)

(def ^{:arglists '([mg])} undirected?
  "Returns `true` if `mg` is an undirected `MultiGraph`."
  m/undirected?)

;; Node Operations
(def ^{:arglists '([mg id] [mg id data])} add-node
  "Adds node `id` (default data `nil`) to `mg`, updating data if already present. O(1)."
  m/add-node)

(def ^{:arglists '([mg id])} remove-node
  "Removes node `id` and all incident edges from `mg`. O(deg(v))."
  m/remove-node)

(def ^{:arglists '([mg id])} has-node?
  "Returns `true` if `id` exists in `mg`. O(1)."
  m/has-node?)

(def ^{:arglists '([mg id] [mg id default])} node-data
  "Returns data associated with `id` (or `default` / `nil` if absent). O(1)."
  m/node-data)

(def ^{:arglists '([mg])} nodes
  "Returns a sequence of all node IDs in `mg`."
  m/nodes)

(def ^{:arglists '([mg])} order
  "Returns the number of nodes in `mg`. O(1)."
  m/order)

(def ^{:arglists '([mg])} node-count
  "Alias for `order`."
  m/node-count)

;; Edge Operations
(def ^{:arglists '([mg from to] [mg from to data])} add-edge
  "Adds an edge from `from` to `to` (default data `1`), auto-ensuring missing
   endpoint nodes with `nil` data.

   Returns `[updated-mg edge-id]` where `edge-id` is a unique sequential integer
   starting at `0`. O(1)."
  m/add-edge)

(def ^{:arglists '([mg edges])} add-edges
  "Adds a sequence of `[from to]` or `[from to data]` tuples to `mg`, returning
   the updated `MultiGraph`."
  m/add-edges)

(def ^{:arglists '([kind edges])} from-edges
  "Creates a `MultiGraph` of `kind` (`:directed` or `:undirected`) from a
   sequence of `[from to]` or `[from to data]` edges."
  m/from-edges)

(def ^{:arglists '([mg edge-id])} remove-edge
  "Removes the single edge with `edge-id` from `mg`. No-op if absent. O(1)."
  m/remove-edge)

(def ^{:arglists '([mg edge-id])} has-edge?
  "Returns `true` if `edge-id` exists in `mg`. O(1)."
  m/has-edge?)

(def ^{:arglists '([mg from to])} has-edge-between?
  "Returns `true` if at least one edge connects `from` to `to`."
  m/has-edge-between?)

(def ^{:arglists '([mg edge-id])} edge
  "Returns `{:id edge-id :from u :to v :data d}` for `edge-id`, or `nil`."
  m/edge)

(def ^{:arglists '([mg edge-id])} edge-data
  "Returns the data payload of `edge-id`, or `nil` if absent. O(1)."
  m/edge-data)

(def ^{:arglists '([mg])} edge-ids
  "Returns a sequence of all edge IDs in `mg`."
  m/edge-ids)

(def ^{:arglists '([mg])} all-edges
  "Returns a vector of `{:id eid :from u :to v :data d}` sorted by `:id`."
  m/all-edges)

(def ^{:arglists '([mg from to])} edges-between
  "Returns a vector of `{:id eid :from u :to v :data d}` for all parallel edges
   from `from` to `to` (in either direction for undirected multigraphs), sorted
   by `:id`."
  m/edges-between)

(def ^{:arglists '([mg] [mg from to])} edge-count
  "Returns edge count:
   - 1-arity `(edge-count mg)`: total number of physical edges in `mg` (O(1))
   - 3-arity `(edge-count mg from to)`: number of parallel edges between `from` and `to`"
  m/edge-count)

(def ^{:arglists '([mg id])} successors
  "Returns a vector of `{:node dst :edge-id eid :data d}` for all outgoing edges
   from `id` (or incident edges for undirected multigraphs), sorted by `:edge-id`."
  m/successors)

(def ^{:arglists '([mg id])} predecessors
  "Returns a vector of `{:node src :edge-id eid :data d}` for all incoming edges
   to `id` (or incident edges for undirected multigraphs), sorted by `:edge-id`."
  m/predecessors)

(def ^{:arglists '([mg id])} out-degree
  "Returns the out-degree of `id`. For undirected multigraphs, each self-loop
   contributes `2` to degree."
  m/out-degree)

(def ^{:arglists '([mg id])} in-degree
  "Returns the in-degree of `id`. For undirected multigraphs, each self-loop
   contributes `2` to degree."
  m/in-degree)

(def ^{:arglists '([mg id])} degree
  "Returns total degree of `id` (`in-degree + out-degree` for directed;
   `out-degree` with self-loops counting as 2 for undirected)."
  m/degree)

;; Collapse to Simple Graph
(def ^{:arglists '([mg] [mg combine-fn])} to-graph
  "Collapses `mg` into a simple `jaal.model/Graph` of the same kind.

   - 1-arity `(to-graph mg)`: deterministic collapse keeping the earliest edge
     (lowest `edge-id`) between each pair of nodes.
   - 2-arity `(to-graph mg combine-fn)`: folds parallel edges in ascending
     `edge-id` order using `(combine-fn existing-data new-data)`."
  m/to-graph)

(def ^{:arglists '([mg])} to-graph-min
  "Collapses parallel edges in `mg` keeping the minimum weight (`min`)."
  m/to-graph-min)

(def ^{:arglists '([mg])} to-graph-max
  "Collapses parallel edges in `mg` keeping the maximum weight (`max`)."
  m/to-graph-max)

(def ^{:arglists '([mg] [mg add-fn])} to-graph-sum
  "Collapses parallel edges in `mg` summing weights (`+` or custom `add-fn`)."
  m/to-graph-sum)

;; Traversal
(def ^{:arglists '([mg source])} bfs
  "Breadth-first search on `MultiGraph` `mg` starting from `source`, returning a
   vector of visited node IDs in discovery order (or `[]` if `source` is absent).

   Tracks both visited nodes and visited edge IDs so parallel edges are handled
   cleanly. O(V + E)."
  traversal/bfs)

(def ^{:arglists '([mg source])} dfs
  "Iterative depth-first search (pre-order) on `MultiGraph` `mg` starting from
   `source`, returning a vector of visited node IDs (or `[]` if `source` absent).

   Stack-safe and edge-ID aware. O(V + E)."
  traversal/dfs)

(def ^{:arglists '([mg from initial folder] [mg from initial folder opts])} fold-walk
  "Edge-ID aware stateful traversal over `MultiGraph` `mg` starting from `from`.

   `folder` is `(fn [acc node-id meta])` returning `[control new-acc]` where:
   - `control` is `:continue`, `:stop` (prune successors of this visit), or `:halt`
   - `meta` is `{:depth d, :parent prev-node, :edge-id eid, :edge-data data}`
     (`:parent`, `:edge-id`, and `:edge-data` are `nil` at `from`).

   `opts` (optional map):
   - `:order` — `:bfs` / `:breadth-first` (default) or `:dfs` / `:depth-first`

   Each physical edge (`edge-id`) is traversed at most once, so parallel edges
   leading to the same target are each delivered with their distinct `:edge-id`.
   Returns `initial` immediately if `from` is absent."
  traversal/fold-walk)

;; Eulerian
(def ^{:arglists '([mg])} has-eulerian-circuit?
  "Returns `true` if `MultiGraph` `mg` contains an Eulerian circuit (a closed
   walk traversing every physical edge ID exactly once). Returns `false` for
   empty or edgeless multigraphs. O(V + E)."
  eulerian/has-eulerian-circuit?)

(def ^{:arglists '([mg])} has-eulerian-path?
  "Returns `true` if `MultiGraph` `mg` contains an Eulerian path traversing
   every physical edge ID exactly once. Returns `false` for empty or edgeless
   multigraphs. O(V + E)."
  eulerian/has-eulerian-path?)

(def ^{:arglists '([mg])} eulerian-circuit
  "Finds an Eulerian circuit in `MultiGraph` `mg` using iterative Hierholzer's
   algorithm. Returns a vector of `edge-id`s in traversal order, or `nil` if
   no Eulerian circuit exists. O(V + E)."
  eulerian/eulerian-circuit)

(def ^{:arglists '([mg])} eulerian-path
  "Finds an Eulerian path in `MultiGraph` `mg` using iterative Hierholzer's
   algorithm. Returns a vector of `edge-id`s in traversal order, or `nil` if
   no Eulerian path exists. O(V + E)."
  eulerian/eulerian-path)

;; Cycle Check & Topological Sort (Parallel-Edge Aware)

(defn- has-parallel-undirected-edges?
  [mg]
  (let [res (reduce-kv (fn [seen _ [u v _]]
                         (let [k (hash-set u v)]
                           (if (contains? seen k)
                             (reduced ::parallel)
                             (conj seen k))))
                       #{}
                       (:edges mg))]
    (= ::parallel res)))

(defn cyclic?
  "Returns `true` if `MultiGraph` `mg` contains a cycle.

   - Undirected: parallel edges between the same pair `{u, v}` form a 2-cycle,
     and self-loops or length >= 3 cycles also count as cycles.
   - Directed: parallel same-direction edges do not form a cycle, while
     self-loops, opposite-direction 2-cycles, and longer directed cycles do.

   Time complexity: O(V + E)."
  [mg]
  (if (m/undirected? mg)
    (or (has-parallel-undirected-edges? mg)
        (cyc/cyclic? (m/to-graph mg)))
    (cyc/cyclic? (m/to-graph mg))))

(defn acyclic?
  "Returns `true` if `MultiGraph` `mg` contains no cycles."
  [mg]
  (not (cyclic? mg)))

(defn topological-sort
  "Returns a topological ordering vector for directed `MultiGraph` `mg`, or
   `nil` if `mg` contains a cycle. Throws if `mg` is undirected. O(V + E)."
  [mg]
  (when-not (m/directed? mg)
    (throw (ex-info "topological-sort expects a directed MultiGraph"
                    {:kind (m/kind mg)})))
  (tsort/topological-sort (m/to-graph mg)))
