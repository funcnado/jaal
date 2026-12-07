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
(def multigraph? m/multigraph?)
(def new-graph m/new-graph)
(def directed m/directed)
(def undirected m/undirected)
(def kind m/kind)
(def directed? m/directed?)
(def undirected? m/undirected?)

;; Node Operations
(def add-node m/add-node)
(def remove-node m/remove-node)
(def has-node? m/has-node?)
(def node-data m/node-data)
(def nodes m/nodes)
(def order m/order)
(def node-count m/node-count)

;; Edge Operations
(def add-edge m/add-edge)
(def add-edges m/add-edges)
(def from-edges m/from-edges)
(def remove-edge m/remove-edge)
(def has-edge? m/has-edge?)
(def has-edge-between? m/has-edge-between?)
(def edge m/edge)
(def edge-data m/edge-data)
(def edge-ids m/edge-ids)
(def all-edges m/all-edges)
(def edges-between m/edges-between)
(def edge-count m/edge-count)
(def successors m/successors)
(def predecessors m/predecessors)
(def out-degree m/out-degree)
(def in-degree m/in-degree)
(def degree m/degree)

;; Collapse to Simple Graph
(def to-graph m/to-graph)
(def to-graph-min m/to-graph-min)
(def to-graph-max m/to-graph-max)
(def to-graph-sum m/to-graph-sum)

;; Traversal
(def bfs traversal/bfs)
(def dfs traversal/dfs)
(def fold-walk traversal/fold-walk)

;; Eulerian
(def has-eulerian-circuit? eulerian/has-eulerian-circuit?)
(def has-eulerian-path? eulerian/has-eulerian-path?)
(def eulerian-circuit eulerian/eulerian-circuit)
(def eulerian-path eulerian/eulerian-path)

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
