(ns jaal.pathfinding
  "Unified entry point for shortest-path, all-pairs, k-shortest, disjoint-path,
   LCA, Brandes, and Chinese Postman algorithms."
  (:require [jaal.pathfinding.impl.a-star :as a-star]
            [jaal.model :as model]
            [jaal.pathfinding.all-pairs :as all-pairs]
            [jaal.pathfinding.impl.bellman-ford :as bf]
            [jaal.pathfinding.bidirectional :as bidir]
            [jaal.pathfinding.brandes :as brandes]
            [jaal.pathfinding.impl.chinese-postman :as cpp]
            [jaal.pathfinding.impl.dijkstra :as dijkstra]
            [jaal.pathfinding.disjoint :as disjoint]
            [jaal.pathfinding.impl.lca :as lca-ns]
            [jaal.pathfinding.path :as path]
            [jaal.pathfinding.yen :as yen]
            [jaal.traversal :as traversal]))

;; Unweighted shortest paths
(defn shortest-path-unweighted
  "Finds the shortest unweighted path from `from` to `to` using BFS (no heap).
   Returns `{:nodes [from ... to], :weight hop-count}`, or `nil` if unreachable."
  [g from to]
  (when-let [nodes (traversal/find-path g from to)]
    (path/make-path nodes (dec (count nodes)))))

(def ^{:arglists '([g])} all-pairs-unweighted
  "Computes unweighted shortest-path distances between all reachable node pairs
   using BFS from each node.
   Returns nested map `{u {v dist}}` (only reachable pairs included; `{u {u 0}}`).

   Time complexity: O(V * (V + E)). Space complexity: O(V^2)."
  all-pairs/all-pairs-unweighted)

;; Single-source & heuristic shortest paths
(def ^{:arglists '([g from to] [g from to opts])} dijkstra
  "Finds the shortest path from `from` to `to` in `g` (non-negative weights).
   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:nodes [from ... to], :weight total}`, or `nil` if unreachable."
  dijkstra/shortest-path)

(def ^{:arglists '([g from] [g from opts])} single-source-distances
  "Computes shortest-path distances from `from` to all reachable nodes in `g`.
   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns a map `{node-id distance}`, or `{}` if `from` is not in `g`."
  dijkstra/single-source-distances)

(def ^{:arglists '([g from to] [g from to opts])} widest-path
  "Finds the maximum-capacity (bottleneck) path from `from` to `to` in `g`,
   maximizing the minimum edge weight along the path.

   `opts` (optional map): `:compare` (default `compare`).
   Returns `{:nodes [from ... to], :weight bottleneck}`, or `nil` if unreachable.
   When `from == to` (and present in `g`), returns `{:nodes [from], :weight nil}`."
  dijkstra/widest-path)

(def ^{:arglists '([g from to heuristic-fn] [g from to heuristic-fn opts])} a-star
  "Finds the shortest path from `from` to `to` in graph `g` using A* with
   `heuristic-fn` of `(fn [node target])` (or 1-arity via `opts` when delegating).

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:nodes [from ... to], :weight total}`, or `nil` if unreachable or
   if either endpoint is not in `g`."
  a-star/shortest-path)

(def ^{:arglists '([g from to])} bidirectional-bfs
  "Finds the shortest unweighted path from `from` to `to` using bidirectional BFS.
   Returns `{:nodes [from ... to], :weight hop-count}`, or `nil` if unreachable."
  bidir/shortest-path-unweighted)

(def ^{:arglists '([g from to] [g from to opts])} bidirectional-dijkstra
  "Finds the shortest weighted path from `from` to `to` using bidirectional
   Dijkstra (non-negative weights).

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:nodes [from ... to], :weight total}`, or `nil` if unreachable."
  bidir/shortest-path)

(def ^{:arglists '([g from to] [g from to opts])} bellman-ford
  "Finds the shortest path from `from` to `to` in `g`, supporting negative edge
   weights.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns:
   - `{:nodes [from ... to], :weight total}` if a shortest path exists
   - `nil` if `to` is unreachable (or either endpoint is absent)
   - `:negative-cycle` if a negative-weight cycle is reachable from `from`"
  bf/shortest-path)

(def ^{:arglists '([g from] [g from opts])} negative-cycle?
  "Returns true if a negative-weight cycle is reachable from `from` in `g`."
  bf/negative-cycle?)

(def ^{:arglists '([g] [g from] [g from opts])} negative-cycle
  "Finds a simple negative-weight cycle in `g` using Bellman-Ford, returning
   `{:nodes [v0 v1 ... v0], :weight total}` or `nil` if none exists.
   1-arity searches the entire graph; 2/3-arity searches cycles reachable from
   `from` (or the entire graph when `from` is `nil`)."
  bf/negative-cycle)

;; Implicit weighted shortest paths (state-space search)
(def ^{:arglists '([from successors-fn goal-pred] [from successors-fn goal-pred opts])} implicit-dijkstra
  "Finds a shortest path in an implicit weighted graph using Dijkstra's algorithm.
   `successors-fn` returns `[next-state weight]` pairs; `goal-pred` tests goal states.
   `opts` supports `:zero`, `:add`, `:compare`, and `:key-fn`."
  dijkstra/implicit-shortest-path)

(def ^{:arglists '([from successors-fn goal-pred heuristic-fn] [from successors-fn goal-pred heuristic-fn opts])} implicit-a-star
  "Finds a shortest path in an implicit weighted graph using A*.

   - `from`: starting state
   - `successors-fn`: `(fn [state])` returning a sequence of `[next-state weight]` pairs
   - `goal-pred`: `(fn [state])` returning truthy on goal states
   - `heuristic-fn`: `(fn [state])` estimating remaining cost to goal
   - `opts` (optional map):
       - `:zero`    — weight identity (default `0`)
       - `:add`     — weight addition fn (default `+`)
       - `:compare` — 3-way weight comparator (default `compare`)
       - `:key-fn`  — state deduplication key fn (default `identity`)

   Returns `{:nodes [from ... goal], :weight total-cost}`, or `nil` if unreachable."
  a-star/implicit-shortest-path)

(def ^{:arglists '([from successors-fn goal-pred] [from successors-fn goal-pred opts])} implicit-bellman-ford
  "Finds a shortest path in an implicit weighted graph using Bellman-Ford,
   supporting negative edge weights and negative-cycle detection.

   - `from`: starting state
   - `successors-fn`: `(fn [state])` returning a sequence of `[next-state weight]` pairs
   - `goal-pred`: `(fn [state])` returning truthy for goal states
   - `opts` (optional map):
       - `:zero`           — weight identity (default `0`)
       - `:add`            — weight addition fn (default `+`)
       - `:compare`        — 3-way weight comparator (default `compare`)
       - `:key-fn`         — state deduplication key fn (default `identity`)
       - `:max-iterations` — upper bound on relaxation passes before declaring a
                             negative cycle (default `1000`)

   Relaxes until convergence so negative weights always yield the true optimal
   goal path. Returns `{:nodes [from ... goal], :weight total}`, `nil` if no
   goal is reachable, or `:negative-cycle` if distances keep decreasing past
   `:max-iterations`."
  bf/implicit-shortest-path)

;; All-pairs & matrices
(def ^{:arglists '([g] [g opts])} floyd-warshall
  "Computes all-pairs shortest path distances using Floyd-Warshall, supporting
   negative edge weights and negative cycle detection.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{[u v] dist}` for all reachable pairs (including `[u u] => zero`),
   or `:negative-cycle` if any negative-weight cycle exists.

   Time complexity: O(V^3). Space complexity: O(V^2)."
  all-pairs/floyd-warshall)

(def ^{:arglists '([g] [g opts])} johnson
  "Computes all-pairs shortest path distances in sparse graphs with possible
   negative edge weights using Johnson's algorithm (Bellman-Ford reweighting
   followed by V runs of Dijkstra).

   `opts` (optional map): `:zero` (0), `:add` (+), `:subtract` (-), `:compare` (`compare`).
   Returns `{[u v] dist}` for all reachable pairs, or `:negative-cycle` if any
   negative-weight cycle exists.

   Time complexity: O(V^2 log V + V * E). Space complexity: O(V^2)."
  all-pairs/johnson)

(def ^{:arglists '([g] [g poi-nodes] [g poi-nodes opts])} distance-matrix
  "Computes shortest-path distances between all pairs of `poi-nodes` (defaults
   to all nodes in `g`).

   Automatically runs Dijkstra per POI for non-negative edge weights (faster
   when `|poi-nodes| << V`), or delegates to `floyd-warshall` if negative weights
   are present.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{[u v] dist}` for reachable POI pairs, or `:negative-cycle`."
  all-pairs/distance-matrix)

;; K-shortest, disjoint, Brandes, LCA & Chinese Postman
(def ^{:arglists '([g from to k] [g from to k opts])} k-shortest-paths
  "Finds up to `k` shortest loopless paths from `from` to `to` in `g` using
   Yen's algorithm (non-negative edge weights).

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns a vector of path maps `[{:nodes [...], :weight w} ...]` ordered by
   non-decreasing weight (empty vector if unreachable)."
  yen/k-shortest-paths)

(defn all-shortest-paths
  "Finds all shortest simple paths from `from` to `to` in `g` (non-negative
   edge weights) using Brandes shortest-path DAG discovery.

   `opts` (optional map):
   - `:zero`      — weight identity (default `0`)
   - `:add`       — weight addition (default `+`)
   - `:compare`   — 3-way weight comparator (default `compare`)
   - `:max-paths` — optional maximum number of paths to return (default unlimited)

   Returns a vector of path maps `[{:nodes [...], :weight total} ...]` (empty
   vector if unreachable)."
  ([g from to]
   (all-shortest-paths g from to {}))
  ([g from to opts]
   (let [max-paths (:max-paths opts)]
     (when (and (some? max-paths) (not (and (integer? max-paths) (>= max-paths 0))))
       (throw (ex-info "max-paths must be a non-negative integer"
                       {:max-paths max-paths})))
     (cond
       (or (and (some? max-paths) (zero? max-paths))
           (not (model/has-node? g from))
           (not (model/has-node? g to)))
       []

       (= from to)
       [(path/make-path [from] (get opts :zero 0))]

       :else
       (let [{:keys [predecessors distances]} (brandes/discovery g from opts)]
         (if-not (contains? distances to)
           []
           (let [total-w (get distances to)]
             (loop [stk (list [to (list to) #{to}])
                    acc (transient [])
                    cnt 0]
               (if-let [[curr rev-path on-path] (first stk)]
                 (let [rest-stk (rest stk)]
                   (if (= curr from)
                     (let [acc' (conj! acc (path/make-path (vec rev-path) total-w))
                           cnt' (inc cnt)]
                       (if (and (some? max-paths) (>= cnt' max-paths))
                         (persistent! acc')
                         (recur rest-stk acc' cnt')))
                     (let [preds (get predecessors curr [])
                           stk'  (reduce (fn [s p]
                                           (if (contains? on-path p)
                                             s
                                             (conj s [p (conj rev-path p) (conj on-path p)])))
                                         rest-stk
                                         (rseq preds))]
                       (recur stk' acc cnt))))
                 (persistent! acc))))))))))

(defn all-simple-paths
  "Finds all simple (loopless) paths from `from` to `to` in `g` via iterative DFS.

   `opts` (optional map):
   - `:max-depth` — optional maximum number of edges per path (default unlimited)
   - `:max-paths` — optional maximum number of paths to return (default unlimited)

   Returns a vector of node-ID vectors `[[from ... to] ...]` (empty vector if
   unreachable)."
  ([g from to]
   (all-simple-paths g from to {}))
  ([g from to opts]
   (let [max-depth (:max-depth opts)
         max-paths (:max-paths opts)]
     (when (and (some? max-depth) (not (and (integer? max-depth) (>= max-depth 0))))
       (throw (ex-info "max-depth must be a non-negative integer"
                       {:max-depth max-depth})))
     (when (and (some? max-paths) (not (and (integer? max-paths) (>= max-paths 0))))
       (throw (ex-info "max-paths must be a non-negative integer"
                       {:max-paths max-paths})))
     (cond
       (or (and (some? max-paths) (zero? max-paths))
           (not (model/has-node? g from))
           (not (model/has-node? g to)))
       []

       (= from to)
       [[from]]

       (and (some? max-depth) (zero? max-depth))
       []

       :else
       (let [out (:out-edges g)]
         (loop [stk (list [[from] #{from} (seq (keys (get out from)))])
                acc (transient [])
                cnt 0]
           (if-let [[p on-path nbrs] (first stk)]
             (let [rest-stk (rest stk)]
               (if-let [v (first nbrs)]
                 (let [stk1 (if-let [more (next nbrs)]
                              (conj rest-stk [p on-path more])
                              rest-stk)]
                   (cond
                     (contains? on-path v)
                     (recur stk1 acc cnt)

                     (= v to)
                     (let [acc' (conj! acc (conj p to))
                           cnt' (inc cnt)]
                       (if (and (some? max-paths) (>= cnt' max-paths))
                         (persistent! acc')
                         (recur stk1 acc' cnt')))

                     (or (nil? max-depth) (< (count p) max-depth))
                     (recur (conj stk1 [(conj p v) (conj on-path v) (seq (keys (get out v)))])
                            acc cnt)

                     :else
                     (recur stk1 acc cnt)))
                 (recur rest-stk acc cnt)))
             (persistent! acc))))))))

(def ^{:arglists '([g from to] [g from to opts])} suurballe
  "Finds two edge-disjoint paths of minimum total weight from `from` to `to`
   in `g` (directed or undirected, non-negative weights) using Suurballe's
   algorithm.

   `opts` (optional map):
   - `:zero`      — weight identity (default `0`)
   - `:add`       — weight addition (default `+`)
   - `:subtract`  — weight subtraction (default `-`)
   - `:compare`   — 3-way weight comparator (default `compare`)
   - `:weight-fn` — weight extractor for edge data (default #(if (nil? %) 1 %))

   Returns `[path1 path2]` sorted by weight, or `nil` if fewer than two
   edge-disjoint paths exist."
  disjoint/suurballe)

(def ^{:arglists '([g source] [g source opts])} brandes-discovery
  "Runs the weighted Brandes discovery phase from `source` in `g`.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:stack [...] :predecessors {v [u ...]} :sigmas {v count} :distances {v d}}`
   where `:stack` is ordered from farthest to closest node (ready for back-propagation)."
  brandes/discovery)

(def ^{:arglists '([g root])} lca-preprocess
  "Preprocesses a tree `g` rooted at `root` for O(log V) LCA and distance
   queries using binary lifting.

   Returns an `LCAState` record, or `nil` if `root` is absent or `g` is not a
   valid tree connected from `root`."
  lca-ns/preprocess)

(def ^{:arglists '([state a b])} lca
  "Returns the lowest common ancestor of `a` and `b` in preprocessed `state`,
   or `nil` if either node is not in the tree."
  lca-ns/lca)

(def ^{:arglists '([state a b])} tree-distance
  "Returns the unweighted edge distance between `a` and `b` in preprocessed
   tree `state`, or `nil` if either node is not in the tree."
  lca-ns/tree-distance)

(def ^{:arglists '([g])} chinese-postman
  "Solves the Chinese Postman Problem for an undirected graph `g` with
   non-negative edge weights.

   Returns `{:nodes [u1 ... u1], :weight total}` representing a minimum-weight
   closed walk covering every edge at least once, or `nil` if `g` is directed,
   empty, has no edges, or its non-isolated vertices are disconnected."
  cpp/chinese-postman)
