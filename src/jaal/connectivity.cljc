(ns jaal.connectivity
  "Connectivity and component algorithms:
   - `connected-components` & `weakly-connected-components`
   - `strongly-connected-components` (`tarjan`, `kosaraju` & `condensation`)
   - `bridges`, `articulation-points`, `bridges-and-articulation-points`,
     `biconnected-components` & `block-cut-tree`
   - `k-core`, `core-numbers`, `degeneracy`, `shell-decomposition`
   - `reachability-counts` & `reachability-counts-estimate`"
  (:require [jaal.connectivity.analysis :as analysis]
            [jaal.connectivity.impl.k-core :as k-core-ns]
            [jaal.connectivity.reachability :as reachability]
            [jaal.connectivity.scc :as scc]
            [jaal.csr :as csr]
            [jaal.internal.queue :as q]
            [jaal.model :as model]))

(defn- csr-bfs-components
  "Zero-allocation primitive-array BFS over a `CSRGraph` finding connected /
   weakly-connected components in O(V + E) time."
  [g]
  (let [n      (long (:n g))
        undir? (csr/undirected? g)
        bi     (if undir? g (csr/ensure-bidirectional g))
        ns     (:nodes bi)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets bi)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets bi)
        #?(:clj ^ints in-off :cljs in-off)   (:in-offsets bi)
        #?(:clj ^ints in-tgt :cljs in-tgt)   (:in-targets bi)
        #?(:clj ^bytes vis :cljs vis)        (csr/make-bytes n)
        #?(:clj ^ints q-arr :cljs q-arr)     (csr/make-ints n)]
    (loop [start 0
           comps (transient [])]
      (if (< start n)
        (if (zero? (aget vis start))
          (do
            (aset vis start (byte 1))
            (aset q-arr 0 (int start))
            (let [cnt
                  (loop [head 0 tail 1]
                    (if (< head tail)
                      (let [u     (aget q-arr head)
                            lo    (aget out-off u)
                            hi    (aget out-off (inc u))
                            tail1 (loop [k lo t tail]
                                    (if (< k hi)
                                      (let [v (aget out-tgt k)]
                                        (if (zero? (aget vis v))
                                          (do
                                            (aset vis v (byte 1))
                                            (aset q-arr t v)
                                            (recur (inc k) (inc t)))
                                          (recur (inc k) t)))
                                      t))
                            tail2 (if undir?
                                    tail1
                                    (let [ilo (aget in-off u)
                                          ihi (aget in-off (inc u))]
                                      (loop [k ilo t tail1]
                                        (if (< k ihi)
                                          (let [v (aget in-tgt k)]
                                            (if (zero? (aget vis v))
                                              (do
                                                (aset vis v (byte 1))
                                                (aset q-arr t v)
                                                (recur (inc k) (inc t)))
                                              (recur (inc k) t)))
                                          t))))]
                        (recur (inc head) (long tail2)))
                      tail))
                  comp (if (some? ns)
                         (loop [i 0 acc (transient [])]
                           (if (< i cnt)
                             (recur (inc i) (conj! acc (nth ns (aget q-arr i))))
                             (persistent! acc)))
                         (loop [i 0 acc (transient [])]
                           (if (< i cnt)
                             (recur (inc i) (conj! acc (aget q-arr i)))
                             (persistent! acc))))]
              (recur (inc start) (conj! comps comp))))
          (recur (inc start) comps))
        (persistent! comps)))))

(defn- bfs-components
  [g neighbor-fn]
  (loop [remaining (keys (:nodes g))
         visited   #{}
         comps     (transient [])]
    (if-let [start (first remaining)]
      (if (contains? visited start)
        (recur (rest remaining) visited comps)
        (let [[vis' comp]
              (loop [frontier (q/enqueue q/empty-queue start)
                     vis      (conj visited start)
                     c        (transient [])]
                (if-let [[u rest-q] (q/dequeue frontier)]
                  (let [[q' v'] (reduce (fn [[q-acc v-acc] nxt]
                                          (if (contains? v-acc nxt)
                                            [q-acc v-acc]
                                            [(q/enqueue q-acc nxt) (conj v-acc nxt)]))
                                        [rest-q vis]
                                        (neighbor-fn u))]
                    (recur q' v' (conj! c u)))
                  [vis (persistent! c)]))]
          (recur (rest remaining) vis' (conj! comps comp))))
      (persistent! comps))))

(defn connected-components
  "Finds all connected components of `g` (following outgoing/undirected edges).
   For undirected graphs, returns exact connected components. For directed
   graphs, see `weakly-connected-components` or `strongly-connected-components`.

   Returns a vector of component vectors. Time complexity: O(V + E)."
  [g]
  (if (csr/csr? g)
    (csr-bfs-components g)
    (bfs-components g #(model/neighbor-ids g %))))

(defn weakly-connected-components
  "Finds all weakly connected components of `g` (ignoring edge direction).
   Returns a vector of component vectors. Time complexity: O(V + E)."
  [g]
  (if (csr/csr? g)
    (csr-bfs-components g)
    (bfs-components g #(model/neighbor-ids g %))))

(defn connected?
  "Returns true if `g` is empty or has a single (weakly) connected component."
  [g]
  (<= (count (weakly-connected-components g)) 1))

;; Re-exports
(def ^{:arglists '([g])} strongly-connected-components
  "Alias for `tarjan`. Finds all strongly connected components of `g`."
  scc/strongly-connected-components)

(def ^{:arglists '([g])} tarjan
  "Finds all strongly connected components of `g` using iterative Tarjan's
   algorithm.

   Returns a vector of component vectors (each non-empty) in reverse
   topological order of the condensation DAG.

   Time complexity: O(V + E). Space complexity: O(V)."
  scc/tarjan)

(def ^{:arglists '([g])} kosaraju
  "Finds all strongly connected components of `g` using iterative two-pass
   Kosaraju's algorithm, leveraging Jaal's O(1) `model/transpose`.

   Returns a vector of component vectors (in topological order of the
   condensation DAG).

   Time complexity: O(V + E). Space complexity: O(V)."
  scc/kosaraju)

(def ^{:arglists '([g])} condensation
  "Computes the SCC condensation DAG of graph `g`.

   Collapses each strongly connected component into a single vertex `scc-id`
   (0-based index matching `tarjan`) whose node data is `{:nodes scc-vec, :size n}`,
   with a directed edge `su -> sv` whenever `g` has an edge between distinct SCCs.

   Returns `{:dag <jaal.dag.DAG>, :node->scc {node-id scc-id ...}, :sccs [[...] ...]}`.
   Time complexity: O(V + E). Space complexity: O(V + E)."
  scc/condensation)

(def ^{:arglists '([g])} bridges-and-articulation-points
  "Finds all bridges (cut edges) and articulation points (cut vertices) in
   undirected graph `g` using iterative Tarjan DFS.

   Returns `{:bridges [[u v] ...], :articulation-points #{...}}`.
   Throws if `g` is directed.

   Time complexity: O(V + E). Space complexity: O(V)."
  analysis/bridges-and-articulation-points)

(def ^{:arglists '([g])} bridges
  "Returns a vector of bridge edges `[u v]` in undirected graph `g`."
  analysis/bridges)

(def ^{:arglists '([g])} articulation-points
  "Returns a set of articulation points (cut vertices) in undirected graph `g`."
  analysis/articulation-points)

(def ^{:arglists '([g])} biconnected-components
  "Finds all maximal biconnected components (blocks) of undirected graph `g`
   using iterative Tarjan edge-stack DFS.

   Returns a vector of vertex sets `[#{...} ...]`. Self-loops and isolated
   vertices (with no incident non-loop edges) are excluded. Throws if `g` is
   directed. Time complexity: O(V + E)."
  analysis/biconnected-components)

(def ^{:arglists '([g])} block-cut-tree
  "Constructs the block-cut tree (forest for disconnected graphs) of undirected
   graph `g`.

   Returns `{:tree <Graph>, :blocks [#{...} ...], :cut-vertices #{...}}` where
   `:tree` connects `[:cut v]` articulation-point nodes to every `[:block i]`
   biconnected-component node containing `v`. Throws if `g` is directed.
   Time complexity: O(V + E)."
  analysis/block-cut-tree)

(def ^{:arglists '([g k])} k-core
  "Extracts the `k`-core induced subgraph of undirected graph `g`: the maximal
   subgraph in which every vertex has degree at least `k`.

   Throws if `g` is directed or `k` is not a non-negative integer."
  k-core-ns/k-core)

(def ^{:arglists '([g])} core-numbers
  "Computes the core number of every vertex in undirected graph `g` using
   Batagelj-Zaveršnik O(V + E) bucket peeling.

   Self-loops are ignored for neighbor degree counts.
   Returns `{node-id core-number}`. Throws if `g` is directed."
  k-core-ns/core-numbers)

(def ^{:arglists '([g])} degeneracy
  "Returns the degeneracy of undirected graph `g` (the maximum core number,
   or `0` for an empty graph)."
  k-core-ns/degeneracy)

(def ^{:arglists '([g])} shell-decomposition
  "Groups vertices of undirected graph `g` by their exact core number (k-shells).
   Returns `{k #{node-ids...}}`."
  k-core-ns/shell-decomposition)

(def ^{:arglists '([g direction])} reachability-counts
  "Computes the exact number of reachable other nodes (`:descendants` or
   `:ancestors`) for every node in `g`.

   Returns `{node-id count}` (excluding the node itself)."
  reachability/counts)

(def ^{:arglists '([g direction])} reachability-counts-estimate
  "Estimates the number of reachable other nodes (`:descendants` or `:ancestors`)
   for every node in `g` using HyperLogLog sketches (O(V) space, ~3.25% error).

   Returns `{node-id estimated-count}` (excluding the node itself)."
  reachability/counts-estimate)
