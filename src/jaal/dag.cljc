(ns jaal.dag
  "Acyclicity-enforced Directed Acyclic Graph (`DAG`) model and unified facade
   for DAG algorithms.

   Wraps a directed `jaal.model/Graph` and enforces acyclicity on construction
   and every edge insertion, providing O(1) `to-graph` unwrapping."
  (:refer-clojure :exclude [ancestors descendants])
  (:require [jaal.dag.algorithm :as alg]
            [jaal.internal.queue :as q]
            [jaal.model :as model]
            [jaal.property.cyclicity :as cyc]
            [jaal.transform :as tx]))

(defrecord DAG [graph])

(defn dag?
  "Returns `true` if `x` is a `DAG`."
  [x]
  (instance? DAG x))

(defn- ensure-dag!
  [x]
  (when-not (dag? x)
    (throw (ex-info (str "Expected a jaal.dag.DAG, got: " (pr-str x))
                    {:value x}))))

(defn new-dag
  "Creates a new empty `DAG`. O(1)."
  []
  (->DAG (model/directed)))

(defn to-graph
  "Unwraps `dag` into its underlying directed `Graph` in O(1) time."
  [dag]
  (ensure-dag! dag)
  (:graph dag))

(defn from-graph
  "Creates a `DAG` from directed `Graph` `g` if it is acyclic; returns `nil` if
   `g` is undirected or contains a cycle. O(V + E)."
  [g]
  (when (and (model/directed? g) (cyc/acyclic? g))
    (->DAG g)))

(defn from-graph!
  "Like `from-graph`, but throws `ex-info` if `g` is undirected or cyclic."
  [g]
  (or (from-graph g)
      (throw (ex-info (if (model/undirected? g)
                        "Cannot create DAG from an undirected graph"
                        "Cannot create DAG from a graph containing cycles")
                      {:reason (if (model/undirected? g) :undirected :cycle-detected)}))))

(defn from-edges
  "Creates a `DAG` from a sequence of `[from to]` or `[from to weight]` tuples
   (default weight `1`). Returns `nil` if the edges form a cycle. O(V + E)."
  ([edges]
   (from-edges edges 1))
  ([edges default-weight]
   (let [g (reduce (fn [acc e]
                     (let [[u v w] e]
                       (model/add-edge-ensure acc u v (if (= 3 (count e)) w default-weight) nil)))
                   (model/directed)
                   edges)]
     (from-graph g))))

(defn from-edges!
  "Like `from-edges`, but throws `ex-info` if the edges form a cycle."
  ([edges]
   (from-edges! edges 1))
  ([edges default-weight]
   (or (from-edges edges default-weight)
       (throw (ex-info "Cannot create DAG from edges containing cycles"
                       {:reason :cycle-detected})))))

;; =============================================================================
;; Modification (Acyclicity Preserved)
;; =============================================================================

(defn- reachable?
  [g from target]
  (if-not (and (model/has-node? g from) (model/has-node? g target))
    false
    (loop [frontier (q/enqueue q/empty-queue from)
           visited  #{from}]
      (if-let [[u rest-q] (q/dequeue frontier)]
        (if (= u target)
          true
          (let [[q' v' hit?]
                (reduce (fn [[qa va _] nb]
                          (cond
                            (= nb target)    (reduced [qa va true])
                            (contains? va nb) [qa va false]
                            :else            [(q/enqueue qa nb) (conj va nb) false]))
                        [rest-q visited false]
                        (keys (get-in g [:out-edges u])))]
            (if hit?
              true
              (recur q' v'))))
        false))))

(defn add-node
  "Adds node `id` (with optional `data`, default `nil`) to `dag`. Infallible, O(1)."
  ([dag id]
   (add-node dag id nil))
  ([dag id data]
   (ensure-dag! dag)
   (->DAG (model/add-node (:graph dag) id data))))

(defn remove-node
  "Removes node `id` and all incident edges from `dag`. Infallible, O(deg(v))."
  [dag id]
  (ensure-dag! dag)
  (->DAG (model/remove-node (:graph dag) id)))

(defn remove-edge
  "Removes edge `from -> to` from `dag`. Infallible, O(1)."
  [dag from to]
  (ensure-dag! dag)
  (->DAG (model/remove-edge (:graph dag) from to)))

(defn add-edge
  "Adds directed edge `from -> to` (default weight `1`) to `dag`, auto-ensuring
   endpoint nodes. Returns updated `DAG`, or `nil` if the edge would create a
   cycle (including self-loops). O(V + E)."
  ([dag from to]
   (add-edge dag from to 1))
  ([dag from to weight]
   (ensure-dag! dag)
   (let [g (:graph dag)]
     (when-not (or (= from to) (reachable? g to from))
       (->DAG (model/add-edge-ensure g from to weight nil))))))

(defn add-edge!
  "Like `add-edge`, but throws `ex-info` if adding `from -> to` creates a cycle."
  ([dag from to]
   (add-edge! dag from to 1))
  ([dag from to weight]
   (or (add-edge dag from to weight)
       (throw (ex-info (str "Cycle detected when adding edge " (pr-str from) " -> " (pr-str to))
                       {:reason :cycle-detected :from from :to to})))))

(defn add-edges
  "Adds a sequence of `[from to]` or `[from to weight]` edges to `dag`.
   Returns updated `DAG`, or `nil` if any edge would introduce a cycle."
  [dag edges]
  (ensure-dag! dag)
  (reduce (fn [acc e]
            (let [[u v w] e
                  nxt     (if (= 3 (count e))
                            (add-edge acc u v w)
                            (add-edge acc u v))]
              (or nxt (reduced nil))))
          dag
          edges))

(defn add-edges!
  "Like `add-edges`, but throws `ex-info` on cycle detection."
  [dag edges]
  (ensure-dag! dag)
  (reduce (fn [acc e]
            (let [[u v w] e]
              (if (= 3 (count e))
                (add-edge! acc u v w)
                (add-edge! acc u v))))
          dag
          edges))

;; =============================================================================
;; Queries (O(1) / O(deg) Delegation to Underlying Graph)
;; =============================================================================

(defn has-node?
  "Returns true if `id` is present in `dag`."
  [dag id]
  (model/has-node? (to-graph dag) id))

(defn has-edge?
  "Returns true if a directed edge `u -> v` exists in `dag`."
  [dag u v]
  (model/has-edge? (to-graph dag) u v))

(defn node-data
  "Returns the data map/value associated with `id` in `dag`, or `nil`."
  [dag id]
  (model/node-data (to-graph dag) id))

(defn edge-data
  "Returns the weight/data associated with edge `u -> v` in `dag`, or `nil`."
  [dag u v]
  (model/edge-data (to-graph dag) u v))

(defn nodes
  "Returns a sequence of all node IDs in `dag`."
  [dag]
  (model/nodes (to-graph dag)))

(defn order
  "Returns the number of nodes in `dag`."
  [dag]
  (model/order (to-graph dag)))

(defn edge-count
  "Returns the number of directed edges in `dag`."
  [dag]
  (model/edge-count (to-graph dag)))

(defn in-degree
  "Returns the number of incoming edges to `id` in `dag`."
  [dag id]
  (model/in-degree (to-graph dag) id))

(defn out-degree
  "Returns the number of outgoing edges from `id` in `dag`."
  [dag id]
  (model/out-degree (to-graph dag) id))

(defn successors
  "Returns a map `{dst weight}` of outgoing neighbors of `id` in `dag`."
  [dag id]
  (model/successors (to-graph dag) id))

(defn predecessors
  "Returns a map `{src weight}` of incoming neighbors of `id` in `dag`."
  [dag id]
  (model/predecessors (to-graph dag) id))

(defn successor-ids
  "Returns a sequence of outgoing neighbor IDs of `id` in `dag`."
  [dag id]
  (model/successor-ids (to-graph dag) id))

(defn predecessor-ids
  "Returns a sequence of incoming neighbor IDs of `id` in `dag`."
  [dag id]
  (model/predecessor-ids (to-graph dag) id))

;; =============================================================================
;; DAG Algorithm Re-exports
;; =============================================================================

(def ^{:arglists '([dag])} topological-sort
  "Returns a topological ordering vector of all nodes in `dag`.
   Total function: O(V + E)."
  alg/topological-sort)

(def ^{:arglists '([dag])} topological-generations
  "Partitions `dag` into topological generations (vector of vectors).
   Each generation contains nodes with the same longest hop-distance from
   sources — nodes within the same generation have no dependencies on each other
   and can be processed in parallel.

   Time complexity: O(V + E)."
  alg/topological-generations)

(def ^{:arglists '([dag] [dag opts] [dag from to] [dag from to opts])} longest-path
  "Finds a maximum-weight path in weighted `dag` in O(V + E) time.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).

   - 1/2-arity `(longest-path dag)` / `(longest-path dag opts)`: finds the global
     critical path across all nodes. Returns `{:nodes [...] :weight w}`
     (`{:nodes [] :weight zero}` if empty).
   - 3/4-arity `(longest-path dag from to)` / `(longest-path dag from to opts)`:
     finds the longest path from `from` to `to`. Returns `{:nodes [...] :weight w}`
     or `nil` if unreachable."
  alg/longest-path)

(def ^{:arglists '([dag from to] [dag from to opts])} shortest-path
  "Finds the minimum-weight path from `from` to `to` in weighted `dag`
   (supports negative edge weights and custom weight algebras) in O(V + E) time.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:nodes [...] :weight w}` or `nil` if unreachable."
  alg/shortest-path)

(def ^{:arglists '([dag from] [dag from opts])} single-source-distances
  "Computes shortest distances from `from` to all reachable nodes in `dag`
   (supports negative edge weights and custom weight algebras) in O(V + E) time.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{node dist ...}`, or `{}` if `from` is not present."
  alg/single-source-distances)

(def ^{:arglists '([dag])} sources
  "Returns a vector of all source nodes (`in-degree == 0`) in `dag`. O(V)."
  alg/sources)

(def ^{:arglists '([dag])} sinks
  "Returns a vector of all sink nodes (`out-degree == 0`) in `dag`. O(V)."
  alg/sinks)

(def ^{:arglists '([dag node])} ancestors
  "Returns the set of all ancestors of `node` in `dag` (including `node` itself),
   or `#{}` if `node` is not in `dag`. O(V + E)."
  alg/ancestors)

(def ^{:arglists '([dag node])} descendants
  "Returns the set of all descendants of `node` in `dag` (including `node` itself),
   or `#{}` if `node` is not in `dag`. O(V + E)."
  alg/descendants)

(def ^{:arglists '([dag from to])} path-count
  "Counts the exact number of distinct directed paths from `from` to `to` in
   `dag` in O(V + E) time (uses arbitrary-precision arithmetic on CLJ)."
  alg/path-count)

(def ^{:arglists '([dag node-a node-b])} lowest-common-ancestors
  "Returns the set of all Lowest Common Ancestors (LCAs) of `node-a` and `node-b`
   in `dag` — common ancestors that are not proper ancestors of any other common
   ancestor. Returns `#{}` if either node is missing or no common ancestor exists.

   Time complexity: O(V + E)."
  alg/lowest-common-ancestors)

(defn transitive-closure
  "Computes the transitive closure of `dag`, returning a new `DAG` containing an
   edge `u -> v` whenever `v` is reachable from `u` via one or more edges.

   Time complexity: O(V * (V + E))."
  [dag]
  (ensure-dag! dag)
  (->DAG (tx/transitive-closure (:graph dag))))

(defn transitive-reduction
  "Computes the unique minimal transitive reduction of `dag`, returning a new
   `DAG` with the fewest edges preserving exact reachability.

   Time complexity: O(V * (V + E))."
  [dag]
  (ensure-dag! dag)
  (->DAG (tx/transitive-reduction (:graph dag))))
