(ns jaal.transform
  "Graph transformations, set-algebraic operations, graph products,
   contraction, transitive closure/reduction, and structural comparison.

   Consolidates unary graph transformations and binary graph operations into
   one cohesive, pure-functional `.cljc` namespace."
  (:refer-clojure :exclude [complement])
  (:require [clojure.set :as cset]
            [jaal.model :as model]
            [jaal.traversal :as traversal]
            [jaal.traversal.sort :as tsort]))

;; =============================================================================
;; Internal Helpers
;; =============================================================================

(defn- ensure-same-kind!
  [g1 g2]
  (when (not= (:kind g1) (:kind g2))
    (throw (ex-info (str "Graphs must have the same kind, got: "
                         (:kind g1) " and " (:kind g2))
                    {:kind-1 (:kind g1) :kind-2 (:kind g2)}))))

(defn- unique-edges
  "Returns a sequence of `[u v w]` triples for `g`, yielding each undirected
   edge only once (works for arbitrary non-comparable node IDs)."
  [g]
  (let [out (:out-edges g)]
    (if (model/directed? g)
      (for [[u nbrs] out
            [v w]    nbrs]
        [u v w])
      (loop [entries (seq out)
             seen    #{}
             acc     (transient [])]
        (if-let [[u nbrs] (first entries)]
          (let [[seen' acc']
                (reduce-kv (fn [[s a] v w]
                             (let [pair (hash-set u v)]
                               (if (contains? s pair)
                                 [s a]
                                 [(conj s pair) (conj! a [u v w])])))
                           [seen acc]
                           nbrs)]
            (recur (rest entries) seen' acc'))
          (persistent! acc))))))

(defn- build-in-edges
  "Builds canonical `in-edges` map from `out-edges` (dropping empty inner maps)."
  [out-edges]
  (reduce-kv (fn [in-acc src nbrs]
               (reduce-kv (fn [acc dst w]
                            (assoc-in acc [dst src] w))
                          in-acc
                          nbrs))
             {}
             out-edges))

(defn- prune-adj
  "Filters an adjacency map to keep only entries whose endpoints are in `allowed-set`,
   removing any empty inner maps."
  [adj allowed-set]
  (reduce-kv (fn [acc src nbrs]
               (if (contains? allowed-set src)
                 (let [kept (reduce-kv (fn [inner dst w]
                                         (if (contains? allowed-set dst)
                                           (assoc inner dst w)
                                           inner))
                                       {}
                                       nbrs)]
                   (if (seq kept)
                     (assoc acc src kept)
                     acc))
                 acc))
             {}
             adj))

(defn- assoc-nonempty
  [m k inner]
  (if (seq inner)
    (assoc m k inner)
    (dissoc m k)))

;; =============================================================================
;; Structure & Direction Conversions
;; =============================================================================

(def transpose
  "Reverses all edge directions in O(1) time. No-op for undirected graphs."
  model/transpose)

(defn add-self-loops
  "Adds self-loops `u -> u` with `default-weight` (default `1`) to all nodes
   that do not already have one. Existing self-loops are preserved."
  ([g]
   (add-self-loops g 1))
  ([g default-weight]
   (reduce (fn [acc id]
             (if (model/has-edge? acc id id)
               acc
               (model/add-edge acc id id default-weight)))
           g
           (keys (:nodes g)))))

(defn remove-self-loops
  "Removes all self-loops (`u -> u`) from `g`."
  [g]
  (let [out' (reduce-kv (fn [acc src nbrs]
                          (let [cleaned (dissoc nbrs src)]
                            (if (seq cleaned)
                              (assoc acc src cleaned)
                              acc)))
                        {}
                        (:out-edges g))
        in'  (if (model/undirected? g)
               out'
               (reduce-kv (fn [acc dst nbrs]
                            (let [cleaned (dissoc nbrs dst)]
                              (if (seq cleaned)
                                (assoc acc dst cleaned)
                                acc)))
                          {}
                          (:in-edges g)))]
    (model/->Graph (:kind g) (:nodes g) out' in')))

(defn to-directed
  "Converts an undirected graph to a directed graph in O(1) time (bidirectional
   edges become paired directed edges). No-op if already directed."
  [g]
  (if (model/directed? g)
    g
    (model/->Graph :directed (:nodes g) (:out-edges g) (:in-edges g))))

(defn to-undirected
  "Converts a directed graph to an undirected graph by mirroring edges
   symmetrically. When both `u -> v` and `v -> u` exist, combines their weights
   via `(resolve-fn weight-uv weight-vu)` (defaults to keeping the first).
   No-op if already undirected."
  ([g]
   (to-undirected g (fn [w1 _w2] w1)))
  ([g resolve-fn]
   (if (model/undirected? g)
     g
     (let [out     (:out-edges g)
           sym-out (reduce-kv
                    (fn [acc src nbrs]
                      (reduce-kv
                       (fn [a dst w]
                         (if (= src dst)
                           (assoc-in a [src src] w)
                           (let [existing (get-in a [dst src] ::not-found)
                                 w'       (if (= ::not-found existing)
                                            w
                                            (resolve-fn existing w))]
                             (-> a
                                 (assoc-in [src dst] w')
                                 (assoc-in [dst src] w')))))
                       acc
                       nbrs))
                    {}
                    out)]
       (model/->Graph :undirected (:nodes g) sym-out sym-out)))))

;; =============================================================================
;; Node & Edge Mapping / Filtering
;; =============================================================================

(defn map-nodes
  "Transforms every node's data via `(f data)`, preserving graph topology."
  [g f]
  (let [nodes' (reduce-kv (fn [acc id data]
                            (assoc acc id (f data)))
                          {}
                          (:nodes g))]
    (model/->Graph (:kind g) nodes' (:out-edges g) (:in-edges g))))

(defn map-nodes-indexed
  "Transforms every node's data via `(f id data)`, preserving graph topology."
  [g f]
  (let [nodes' (reduce-kv (fn [acc id data]
                            (assoc acc id (f id data)))
                          {}
                          (:nodes g))]
    (model/->Graph (:kind g) nodes' (:out-edges g) (:in-edges g))))

(defn update-node
  "Updates node `id`'s data by calling `(f current-data)` if `id` exists,
   or sets it to `default` if `id` is absent."
  [g id default f]
  (let [nodes (:nodes g)
        v'    (if (contains? nodes id)
                (f (get nodes id))
                default)]
    (model/->Graph (:kind g) (assoc nodes id v') (:out-edges g) (:in-edges g))))

(defn filter-nodes
  "Keeps only nodes whose data satisfies `(pred data)`, pruning incident edges."
  [g pred]
  (let [kept (reduce-kv (fn [acc id data]
                          (if (pred data) (assoc acc id data) acc))
                        {}
                        (:nodes g))
        ids  (set (keys kept))]
    (model/->Graph (:kind g)
                   kept
                   (prune-adj (:out-edges g) ids)
                   (prune-adj (:in-edges g) ids))))

(defn filter-nodes-indexed
  "Keeps only nodes where `(pred id data)` is truthy, pruning incident edges."
  [g pred]
  (let [kept (reduce-kv (fn [acc id data]
                          (if (pred id data) (assoc acc id data) acc))
                        {}
                        (:nodes g))
        ids  (set (keys kept))]
    (model/->Graph (:kind g)
                   kept
                   (prune-adj (:out-edges g) ids)
                   (prune-adj (:in-edges g) ids))))

(defn relabel-nodes
  "Renames every node ID in `g` via `(f id)`."
  [g f]
  (let [g0 (reduce-kv (fn [acc id data]
                        (model/add-node acc (f id) data))
                      (model/new-graph (:kind g))
                      (:nodes g))]
    (reduce (fn [acc [u v w]]
              (model/add-edge acc (f u) (f v) w))
            g0
            (unique-edges g))))

(defn normalize-node-ids
  "Reindexes all node IDs in `g` to contiguous integers `0..n-1` (sorted by ID
   when comparable, otherwise by `(pr-str id)`)."
  [g]
  (let [ks      (keys (:nodes g))
        sorted  (try
                  (sort ks)
                  (catch #?(:clj Exception :cljs :default) _
                    (sort-by pr-str ks)))
        mapping (zipmap sorted (range))]
    (relabel-nodes g mapping)))

(defn map-edges
  "Transforms every edge weight via `(f weight)`, preserving topology."
  [g f]
  (let [map-adj (fn [adj]
                  (reduce-kv (fn [outer src nbrs]
                               (assoc outer src
                                      (reduce-kv (fn [inner dst w]
                                                   (assoc inner dst (f w)))
                                                 {}
                                                 nbrs)))
                             {}
                             adj))
        out'    (map-adj (:out-edges g))
        in'     (if (model/undirected? g)
                  out'
                  (build-in-edges out'))]
    (model/->Graph (:kind g) (:nodes g) out' in')))

(defn map-edges-indexed
  "Transforms every edge weight via `(f src dst weight)`, preserving topology.
   For undirected graphs, evaluates `f` once per undirected edge and stores
   the result symmetrically."
  [g f]
  (let [g0 (model/->Graph (:kind g) (:nodes g) {} {})]
    (reduce (fn [acc [u v w]]
              (model/add-edge acc u v (f u v w)))
            g0
            (unique-edges g))))

(defn update-edge
  "Updates the weight of edge `u -> v` via `(f current-weight)` if present,
   or creates it with `default` if absent. Both `u` and `v` must exist in `g`;
   returns `g` unchanged otherwise."
  [g u v default f]
  (if (and (model/has-node? g u) (model/has-node? g v))
    (let [existing (model/edge-data g u v ::not-found)
          w'       (if (= ::not-found existing)
                     default
                     (f existing))]
      (model/add-edge g u v w'))
    g))

(defn filter-edges
  "Keeps only edges where `(pred src dst weight)` is truthy, preserving all nodes.
   Evaluates `pred` once per edge so `out-edges` and `in-edges` always stay
   strictly synchronized."
  [g pred]
  (let [g0 (model/->Graph (:kind g) (:nodes g) {} {})]
    (reduce (fn [acc [u v w]]
              (if (pred u v w)
                (model/add-edge acc u v w)
                acc))
            g0
            (unique-edges g))))

;; =============================================================================
;; Subgraphs, Complement, Contraction & Closure
;; =============================================================================

(defn subgraph
  "Returns the induced subgraph containing only `node-ids` (present in `g`)
   and all edges between them."
  [g node-ids]
  (let [id-set (set node-ids)
        nodes' (reduce-kv (fn [acc id data]
                            (if (contains? id-set id) (assoc acc id data) acc))
                          {}
                          (:nodes g))
        kept   (set (keys nodes'))]
    (model/->Graph (:kind g)
                   nodes'
                   (prune-adj (:out-edges g) kept)
                   (prune-adj (:in-edges g) kept))))

(defn ego-graph
  "Returns the induced subgraph of all nodes within `radius` hops (default `1`)
   of `node`.

   `opts` (optional map):
   - `:mode` — `:successors` (default, follows outgoing edges in directed graphs)
               or `:neighbors` (follows both incoming and outgoing edges)"
  ([g node]
   (ego-graph g node 1 {}))
  ([g node radius]
   (ego-graph g node radius {}))
  ([g node radius opts]
   (when-not (and (integer? radius) (>= radius 0))
     (throw (ex-info (str "radius must be a non-negative integer, got: " (pr-str radius))
                     {:radius radius})))
   (let [mode (get opts :mode :successors)]
     (when-not (contains? #{:successors :neighbors} mode)
       (throw (ex-info (str "Invalid :mode option: " (pr-str mode)
                            ". Expected :successors or :neighbors.")
                       {:mode mode})))
     (if-not (model/has-node? g node)
       (model/new-graph (:kind g))
       (let [nbr-fn (if (or (model/undirected? g) (= mode :successors))
                      #(model/successor-ids g %)
                      #(model/neighbor-ids g %))
             found  (loop [frontier [node]
                           dist     0
                           visited  #{node}]
                      (if (or (empty? frontier) (>= dist radius))
                        visited
                        (let [[next-f visited']
                              (reduce (fn [[nf vis] u]
                                        (reduce (fn [[nf2 vis2] v]
                                                  (if (contains? vis2 v)
                                                    [nf2 vis2]
                                                    [(conj nf2 v) (conj vis2 v)]))
                                                [nf vis]
                                                (nbr-fn u)))
                                      [[] visited]
                                      frontier)]
                          (recur next-f (inc dist) visited'))))]
         (subgraph g found))))))

(defn complement
  "Returns the complement of `g` (same nodes; an edge exists between distinct
   nodes `u != v` iff it did NOT exist in `g`), using `default-weight` (default `1`)."
  ([g]
   (complement g 1))
  ([g default-weight]
   (let [node-ids (keys (:nodes g))
         old-out  (:out-edges g)
         out'     (reduce (fn [acc src]
                            (let [old-nbrs (get old-out src {})
                                  inner    (reduce (fn [m dst]
                                                     (if (or (= src dst)
                                                             (contains? old-nbrs dst))
                                                       m
                                                       (assoc m dst default-weight)))
                                                   {}
                                                   node-ids)]
                              (if (seq inner)
                                (assoc acc src inner)
                                acc)))
                          {}
                          node-ids)
         in'      (if (model/undirected? g)
                    out'
                    (build-in-edges out'))]
     (model/->Graph (:kind g) (:nodes g) out' in'))))

(defn- merge-adjacent
  [a-edges b-edges combine-weight a b]
  (-> (merge-with combine-weight a-edges b-edges)
      (dissoc a b)))

(defn- redirect-neighbors
  [adj-map edges-to-redirect a b combine-weight]
  (reduce-kv (fn [acc nb w]
               (if (or (= nb a) (= nb b))
                 acc
                 (let [nb-edges (dissoc (get acc nb {}) b)
                       nb-edges' (if (contains? nb-edges a)
                                   (assoc nb-edges a (combine-weight (get nb-edges a) w))
                                   (assoc nb-edges a w))]
                   (assoc-nonempty acc nb nb-edges'))))
             adj-map
             edges-to-redirect))

(defn contract
  "Contracts node `b` into node `a` (removing `b` and redirecting its edges
   to `a`, dropping self-loops between `a` and `b`). Parallel edges created
   by contraction are merged with `(combine-weight w1 w2)` (defaults to
   keeping `w1`). Returns `g` unchanged if `a == b` or either node is absent."
  ([g a b]
   (contract g a b (fn [w1 _w2] w1)))
  ([g a b combine-weight]
   (if (and (not= a b) (model/has-node? g a) (model/has-node? g b))
     (let [b-in    (get (:in-edges g) b {})
           b-out   (get (:out-edges g) b {})
           a-out   (merge-adjacent (get (:out-edges g) a {}) b-out combine-weight a b)
           out'    (-> (:out-edges g)
                       (redirect-neighbors b-in a b combine-weight)
                       (assoc-nonempty a a-out)
                       (dissoc b))
           nodes'  (dissoc (:nodes g) b)]
       (if (model/undirected? g)
         (model/->Graph :undirected nodes' out' out')
         (let [a-in (merge-adjacent (get (:in-edges g) a {}) b-in combine-weight a b)
               in'  (-> (:in-edges g)
                        (redirect-neighbors b-out a b combine-weight)
                        (assoc-nonempty a a-in)
                        (dissoc b))]
           (model/->Graph :directed nodes' out' in'))))
     g)))

(defn quotient-graph
  "Contracts nodes according to `partition` (map of `{node-id block-id}`;
   unmapped nodes stay in their own block), dropping internal block edges.

   `opts` (optional map):
   - `:combine-weight` — `(fn [w1 w2])` for parallel inter-block edges (default `+`)
   - `:combine-data`   — `(fn [d1 d2])` for merging node data in a block (default keeps first)"
  ([g partition]
   (quotient-graph g partition {}))
  ([g partition opts]
   (let [combine-weight (get opts :combine-weight +)
         combine-data   (get opts :combine-data (fn [existing _new] existing))
         block-for      #(get partition % %)
         block-nodes    (reduce-kv (fn [acc node data]
                                     (let [blk (block-for node)]
                                       (if (contains? acc blk)
                                         (assoc acc blk (combine-data (get acc blk) data))
                                         (assoc acc blk data))))
                                   {}
                                   (:nodes g))
         g0             (model/->Graph (:kind g) block-nodes {} {})]
     (reduce (fn [acc [u v w]]
               (let [bu (block-for u)
                     bv (block-for v)]
                 (if (= bu bv)
                   acc
                   (model/add-edge-with-combine acc bu bv w combine-weight))))
             g0
             (unique-edges g)))))

(defn- reachability-dp
  "Computes `{node #{reachable-nodes...}}` for a DAG given its topological order."
  [g sorted-nodes]
  (let [out (:out-edges g)]
    (reduce (fn [acc u]
              (let [succs (keys (get out u))]
                (if (seq succs)
                  (let [reachable (reduce (fn [s child]
                                            (cset/union s (get acc child #{})))
                                          (set succs)
                                          succs)]
                    (assoc acc u reachable))
                  acc)))
            {}
            (rseq sorted-nodes))))

(defn transitive-closure
  "Computes the transitive closure of `g`, adding edges `(u, v)` with
   `default-weight` (default `1`) whenever `v` is reachable from `u` (`u != v`)
   and no direct edge already exists. Existing edge weights are preserved.

   Uses fast reverse-topological DP for DAGs and BFS per node for cyclic or
   undirected graphs."
  ([g]
   (transitive-closure g 1))
  ([g default-weight]
   (if-let [sorted (when (model/directed? g)
                     (tsort/topological-sort g))]
     (let [reach (reachability-dp g sorted)]
       (reduce-kv (fn [acc u targets]
                    (reduce (fn [g-acc v]
                              (if (or (= u v) (model/has-edge? g-acc u v))
                                g-acc
                                (model/add-edge g-acc u v default-weight)))
                            acc
                            targets))
                  g
                  reach))
     (reduce (fn [acc src]
               (let [reachable (rest (traversal/bfs g src))]
                 (reduce (fn [g-acc dst]
                           (if (model/has-edge? g-acc src dst)
                             g-acc
                             (model/add-edge g-acc src dst default-weight)))
                         acc
                         reachable)))
             g
             (keys (:nodes g))))))

(defn transitive-reduction
  "Computes the unique minimal transitive reduction of a directed acyclic graph
   (DAG), removing every edge `u -> v` where `v` is reachable from `u` via an
   indirect path of length >= 2.

   Returns the reduced `Graph`, or `nil` if `g` contains a cycle.
   Throws on undirected graphs."
  [g]
  (when-not (model/directed? g)
    (throw (ex-info "transitive-reduction expects a directed graph"
                    {:kind (:kind g)})))
  (when-let [sorted (tsort/topological-sort g)]
    (let [reach (reachability-dp g sorted)
          out   (:out-edges g)
          redundant
          (for [u     sorted
                :let  [succs (keys (get out u))]
                v     succs
                :when (some (fn [other]
                              (and (not= other v)
                                   (contains? (get reach other) v)))
                            succs)]
            [u v])]
      (reduce (fn [acc [u v]]
                (model/remove-edge acc u v))
              g
              redundant))))

;; =============================================================================
;; Set-Theoretic Operations & Composition
;; =============================================================================

(defn union
  "Returns a graph containing all nodes and edges from `g1` and `g2`.
   Both graphs must have the same kind; `g2`'s node data and edge weights take
   precedence on conflicts."
  [g1 g2]
  (ensure-same-kind! g1 g2)
  (let [merge-outer (fn [o1 o2] (merge-with merge o1 o2))]
    (model/->Graph (:kind g1)
                   (merge (:nodes g1) (:nodes g2))
                   (merge-outer (:out-edges g1) (:out-edges g2))
                   (merge-outer (:in-edges g1) (:in-edges g2)))))

(def compose
  "Composes two graphs by merging overlapping nodes and edges (alias for `union`)."
  union)

(defn intersection
  "Returns a graph containing only nodes and edges present in both `g1` and `g2`
   (keeping node data and edge weights from `g1`). Both graphs must have the
   same kind."
  [g1 g2]
  (ensure-same-kind! g1 g2)
  (let [common (cset/intersection (set (keys (:nodes g1)))
                                  (set (keys (:nodes g2))))]
    (-> g1
        (subgraph common)
        (filter-edges (fn [u v _w] (model/has-edge? g2 u v))))))

(defn difference
  "Returns a graph containing nodes in `g1` that are not in `g2`, along with
   their induced edges. Both graphs must have the same kind."
  [g1 g2]
  (ensure-same-kind! g1 g2)
  (let [only-1 (cset/difference (set (keys (:nodes g1)))
                                (set (keys (:nodes g2))))]
    (subgraph g1 only-1)))

(defn symmetric-difference
  "Returns a graph containing nodes present in exactly one of `g1` or `g2`,
   along with their induced edges (so every resulting edge exists in exactly
   one input graph). Both graphs must have the same kind."
  [g1 g2]
  (ensure-same-kind! g1 g2)
  (union (difference g1 g2) (difference g2 g1)))

(defn disjoint-union
  "Combines `g1` and `g2` without node ID collisions by tagging IDs as `[0 id]`
   for `g1` and `[1 id]` for `g2`. Both graphs must have the same kind."
  [g1 g2]
  (ensure-same-kind! g1 g2)
  (union (relabel-nodes g1 #(vector 0 %))
         (relabel-nodes g2 #(vector 1 %))))

;; =============================================================================
;; Graph Products & Structural Constructions
;; =============================================================================

(defn- product-base
  [g1 g2]
  (ensure-same-kind! g1 g2)
  (reduce-kv (fn [acc u u-data]
               (reduce-kv (fn [a v v-data]
                            (model/add-node a [u v] [u-data v-data]))
                          acc
                          (:nodes g2)))
             (model/new-graph (:kind g1))
             (:nodes g1)))

(defn- add-vertical-product-edges
  [g g1 g2 default-1]
  (let [e2 (unique-edges g2)]
    (reduce (fn [acc u]
              (reduce (fn [a [v1 v2 w2]]
                        (model/add-edge a [u v1] [u v2] [default-1 w2]))
                      acc
                      e2))
            g
            (keys (:nodes g1)))))

(defn- add-horizontal-product-edges
  [g g1 g2 default-2]
  (let [e1 (unique-edges g1)]
    (reduce (fn [acc v]
              (reduce (fn [a [u1 u2 w1]]
                        (model/add-edge a [u1 v] [u2 v] [w1 default-2]))
                      acc
                      e1))
            g
            (keys (:nodes g2)))))

(defn- add-tensor-product-edges
  [g g1 g2]
  (let [e1   (unique-edges g1)
        out2 (:out-edges g2)]
    (reduce (fn [acc [u1 u2 w1]]
              (reduce-kv (fn [a v1 nbrs]
                           (reduce-kv (fn [a2 v2 w2]
                                        (model/add-edge a2 [u1 v1] [u2 v2] [w1 w2]))
                                      a
                                      nbrs))
                         acc
                         out2))
            g
            e1)))

(defn cartesian-product
  "Returns the Cartesian product `g1 □ g2`.
   Nodes are pairs `[u v]` with data `[data-u data-v]`. Edges connect
   `[u v1] -> [u v2]` (weight `[default-1 w2]`) and `[u1 v] -> [u2 v]`
   (weight `[w1 default-2]`). Both graphs must have the same kind."
  ([g1 g2]
   (cartesian-product g1 g2 0 0))
  ([g1 g2 default-1 default-2]
   (-> (product-base g1 g2)
       (add-vertical-product-edges g1 g2 default-1)
       (add-horizontal-product-edges g1 g2 default-2))))

(defn tensor-product
  "Returns the Tensor (Kronecker/direct) product `g1 × g2`.
   Nodes are pairs `[u v]`; an edge `[u1 v1] -> [u2 v2]` (weight `[w1 w2]`)
   exists iff `(u1, u2)` is in `g1` and `(v1, v2)` is in `g2`."
  [g1 g2]
  (-> (product-base g1 g2)
      (add-tensor-product-edges g1 g2)))

(defn strong-product
  "Returns the Strong product `g1 ⊠ g2` (union of Cartesian and Tensor edges)."
  ([g1 g2]
   (strong-product g1 g2 0 0))
  ([g1 g2 default-1 default-2]
   (-> (product-base g1 g2)
       (add-vertical-product-edges g1 g2 default-1)
       (add-horizontal-product-edges g1 g2 default-2)
       (add-tensor-product-edges g1 g2))))

(defn lexicographic-product
  "Returns the Lexicographic product `g1[g2]`.
   Connects `[u1 v1]` to `[u2 v2]` iff `(u1, u2)` is in `g1`, OR `u1 == u2`
   and `(v1, v2)` is in `g2`."
  ([g1 g2]
   (lexicographic-product g1 g2 0 0))
  ([g1 g2 default-1 default-2]
   (let [v2-ids (keys (:nodes g2))
         e1     (unique-edges g1)
         base   (-> (product-base g1 g2)
                    (add-vertical-product-edges g1 g2 default-1))]
     (reduce (fn [acc [u1 u2 w1]]
               (reduce (fn [a v1]
                         (reduce (fn [a2 v2]
                                   (model/add-edge a2 [u1 v1] [u2 v2] [w1 default-2]))
                                 a
                                 v2-ids))
                       acc
                       v2-ids))
             base
             e1))))

(defn line-graph
  "Returns the line graph `L(g)` whose vertices represent the edges of `g`.
   - For directed graphs: vertices are `[u v]` with data `w`; an edge
     `[u v] -> [v y]` exists when `[u v] != [v y]`.
   - For undirected graphs: vertices are sets `#{u v}` with data `w`; two
     distinct edge vertices are adjacent iff they share an endpoint."
  ([g]
   (line-graph g 1))
  ([g default-weight]
   (let [edges (unique-edges g)]
     (if (model/directed? g)
       (let [lg0 (reduce (fn [acc [u v w]]
                           (model/add-node acc [u v] w))
                         (model/directed)
                         edges)]
         (reduce (fn [acc [u v _w]]
                   (reduce (fn [a y]
                             (if (= [u v] [v y])
                               a
                               (model/add-edge a [u v] [v y] default-weight)))
                           acc
                           (model/successor-ids g v)))
                 lg0
                 edges))
       (let [lg0 (reduce (fn [acc [u v w]]
                           (model/add-node acc (hash-set u v) w))
                         (model/undirected)
                         edges)]
         (reduce (fn [acc u]
                   (let [inc-edges (vec (for [v (model/neighbor-ids g u)]
                                          (hash-set u v)))
                         n         (count inc-edges)]
                     (loop [i 0
                            a acc]
                       (if (< i n)
                         (let [e1 (nth inc-edges i)
                               a' (loop [j  (inc i)
                                         a2 a]
                                    (if (< j n)
                                      (let [e2 (nth inc-edges j)]
                                        (recur (inc j)
                                               (if (= e1 e2)
                                                 a2
                                                 (model/add-edge a2 e1 e2 default-weight))))
                                      a2))]
                           (recur (inc i) a'))
                         a))))
                 lg0
                 (keys (:nodes g))))))))

(defn power
  "Returns the `k`-th power graph `g^k`, connecting distinct nodes whose
   shortest unweighted distance in `g` is `<= k`.
   - `k = 0`: same nodes, no edges.
   - `k = 1`: returns `g` unchanged.
   - `k >= 2`: preserves existing edge weights and adds new edges with
     `default-weight` (default `1`)."
  ([g k]
   (power g k 1))
  ([g k default-weight]
   (when-not (and (integer? k) (>= k 0))
     (throw (ex-info (str "k must be a non-negative integer, got: " (pr-str k))
                     {:k k})))
   (cond
     (zero? k)
     (model/->Graph (:kind g) (:nodes g) {} {})

     (= 1 k)
     g

     :else
     (reduce (fn [acc src]
               (let [within-k
                     (traversal/fold-walk
                      g src []
                      (fn [found node {:keys [depth]}]
                        (if (< depth k)
                          [:continue (conj found node)]
                          [:stop (conj found node)])))]
                 (reduce (fn [g-acc dst]
                           (if (or (= src dst) (model/has-edge? g-acc src dst))
                             g-acc
                             (model/add-edge g-acc src dst default-weight)))
                         acc
                         within-k)))
             g
             (keys (:nodes g))))))

;; =============================================================================
;; Structural Comparison
;; =============================================================================

(defn subgraph?
  "Returns true if `potential` is a subgraph of `container` (every node and
   edge in `potential` exists in `container`). Both graphs must have the same kind."
  [potential container]
  (ensure-same-kind! potential container)
  (and (every? #(model/has-node? container %) (keys (:nodes potential)))
       (every? (fn [[u v _]] (model/has-edge? container u v))
               (unique-edges potential))))

(defn- node-signature
  [g id]
  [(model/in-degree g id)
   (model/out-degree g id)
   (model/has-edge? g id id)])

(defn- mapping-consistent?
  [g1 g2 src cand mapping]
  (let [src-out  (get (:out-edges g1) src {})
        cand-out (get (:out-edges g2) cand {})
        src-in   (get (:in-edges g1) src {})
        cand-in  (get (:in-edges g2) cand {})]
    (and (= (contains? src-out src) (contains? cand-out cand))
         (every? (fn [[s c]]
                   (and (= (contains? src-out s) (contains? cand-out c))
                        (= (contains? src-in s) (contains? cand-in c))))
                 mapping))))

(defn- find-isomorphism
  [g1 g2 remaining available mapping]
  (if-let [src (first remaining)]
    (let [sig (node-signature g1 src)]
      (boolean
       (some (fn [cand]
               (when (and (= sig (node-signature g2 cand))
                          (mapping-consistent? g1 g2 src cand mapping))
                 (find-isomorphism g1 g2
                                   (rest remaining)
                                   (disj available cand)
                                   (assoc mapping src cand))))
             available)))
    true))

(defn isomorphic?
  "Returns true if `g1` and `g2` are structurally isomorphic (ignoring node IDs,
   node data, and edge weights). Both graphs must have the same kind."
  [g1 g2]
  (ensure-same-kind! g1 g2)
  (cond
    (not= (model/order g1) (model/order g2))
    false

    (not= (model/edge-count g1) (model/edge-count g2))
    false

    (not= (frequencies (map #(node-signature g1 %) (keys (:nodes g1))))
          (frequencies (map #(node-signature g2 %) (keys (:nodes g2)))))
    false

    :else
    (let [ordered-1 (sort-by #(- (+ (model/in-degree g1 %) (model/out-degree g1 %)))
                             (keys (:nodes g1)))
          avail-2   (set (keys (:nodes g2)))]
      (find-isomorphism g1 g2 ordered-1 avail-2 {}))))
