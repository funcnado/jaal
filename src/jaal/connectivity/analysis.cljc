(ns jaal.connectivity.analysis
  "Tarjan's low-link algorithm for finding bridges (cut edges) and
   articulation points (cut vertices) in undirected graphs.

   Implemented iteratively for O(V + E) time and stack safety on deep graphs."
  (:require [jaal.model :as model]))

(defn bridges-and-articulation-points
  "Finds all bridges (cut edges) and articulation points (cut vertices) in
   undirected graph `g` using iterative Tarjan DFS.

   Returns `{:bridges [[u v] ...], :articulation-points #{...}}`.
   Throws if `g` is directed.

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (when-not (model/undirected? g)
    (throw (ex-info "bridges-and-articulation-points expects an undirected graph"
                    {:kind (:kind g)})))
  (let [out (:out-edges g)]
    (loop [remaining (keys (:nodes g))
           timer     0
           disc      {}
           low       {}
           bridges   (transient [])
           ap-set    #{}]
      (if-let [root (first remaining)]
        (if (contains? disc root)
          (recur (rest remaining) timer disc low bridges ap-set)
          ;; Frame: [u parent nbrs-seq child-count]
          (let [root-nbrs (seq (remove #(= % root) (keys (get out root))))
                [tm ds lw brs aps]
                (loop [call-stk (list [root ::no-parent root-nbrs 0])
                       tm       (inc timer)
                       ds       (assoc disc root timer)
                       lw       (assoc low root timer)
                       brs      bridges
                       aps      ap-set]
                  (if-let [[u par nbrs children] (first call-stk)]
                    (if-let [v (first nbrs)]
                      (let [rest-nbrs (next nbrs)]
                        (cond
                          (= v par)
                          (recur (conj (rest call-stk) [u par rest-nbrs children])
                                 tm ds lw brs aps)

                          (not (contains? ds v))
                          (let [v-nbrs (seq (remove #(= % v) (keys (get out v))))]
                            (recur (-> (rest call-stk)
                                       (conj [u par rest-nbrs (inc children)])
                                       (conj [v u v-nbrs 0]))
                                   (inc tm)
                                   (assoc ds v tm)
                                   (assoc lw v tm)
                                   brs
                                   aps))

                          :else
                          (recur (conj (rest call-stk) [u par rest-nbrs children])
                                 tm ds
                                 (update lw u min (get ds v))
                                 brs aps)))
                      ;; Finished exploring u: propagate low[u] to parent and check bridge/AP
                      (let [rest-call (rest call-stk)]
                        (if (= par ::no-parent)
                          (let [aps' (if (>= children 2) (conj aps u) aps)]
                            (recur rest-call tm ds lw brs aps'))
                          (let [low-u       (get lw u)
                                disc-par    (get ds par)
                                lw'         (update lw par min low-u)
                                brs'        (if (> low-u disc-par) (conj! brs [par u]) brs)
                                ;; Only mark non-root parent as AP here; root handled when root pops
                                par-is-root (= par root)
                                aps'        (if (and (not par-is-root) (>= low-u disc-par))
                                              (conj aps par)
                                              aps)]
                            (recur rest-call tm ds lw' brs' aps')))))
                    [tm ds lw brs aps]))]
            (recur (rest remaining) (long tm) ds lw brs aps)))
        {:bridges             (persistent! bridges)
         :articulation-points ap-set}))))

(defn bridges
  "Returns a vector of bridge edges `[u v]` in undirected graph `g`."
  [g]
  (:bridges (bridges-and-articulation-points g)))

(defn articulation-points
  "Returns a set of articulation points (cut vertices) in undirected graph `g`."
  [g]
  (:articulation-points (bridges-and-articulation-points g)))

(defn- pop-component-vertices
  [edge-stk stop-edge]
  (loop [stk  edge-stk
         vset (transient #{})]
    (if-let [e (first stk)]
      (let [[a b]  e
            vs'    (-> vset (conj! a) (conj! b))
            rest-s (rest stk)]
        (if (= e stop-edge)
          [rest-s (persistent! vs')]
          (recur rest-s vs')))
      [stk (persistent! vset)])))

(defn biconnected-components
  "Finds all maximal biconnected components (blocks) of undirected graph `g`
   using iterative Tarjan edge-stack DFS.

   Each block is a maximal 2-vertex-connected subgraph (or a single bridge edge),
   returned as a vertex set `#{...}`. Self-loops and isolated vertices (having no
   incident non-loop edges) do not form biconnected components.

   Returns a vector of vertex sets `[#{...} ...]`. Throws if `g` is directed.
   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (when-not (model/undirected? g)
    (throw (ex-info "biconnected-components expects an undirected graph"
                    {:kind (:kind g)})))
  (let [out (:out-edges g)]
    (loop [remaining (keys (:nodes g))
           timer     0
           disc      {}
           low       {}
           blocks    (transient [])]
      (if-let [root (first remaining)]
        (if (contains? disc root)
          (recur (rest remaining) timer disc low blocks)
          (let [root-nbrs (seq (remove #(= % root) (keys (get out root))))
                [tm ds lw blks]
                (loop [call-stk (list [root ::no-parent root-nbrs])
                       edge-stk ()
                       tm       (inc timer)
                       ds       (assoc disc root timer)
                       lw       (assoc low root timer)
                       blks     blocks]
                  (if-let [[u par nbrs] (first call-stk)]
                    (if-let [v (first nbrs)]
                      (let [rest-nbrs (next nbrs)]
                        (cond
                          (= v par)
                          (recur (conj (rest call-stk) [u par rest-nbrs])
                                 edge-stk tm ds lw blks)

                          (not (contains? ds v))
                          (let [v-nbrs (seq (remove #(= % v) (keys (get out v))))]
                            (recur (-> (rest call-stk)
                                       (conj [u par rest-nbrs])
                                       (conj [v u v-nbrs]))
                                   (conj edge-stk [u v])
                                   (inc tm)
                                   (assoc ds v tm)
                                   (assoc lw v tm)
                                   blks))

                          (< (long (get ds v)) (long (get ds u)))
                          (recur (conj (rest call-stk) [u par rest-nbrs])
                                 (conj edge-stk [u v])
                                 tm ds
                                 (update lw u min (get ds v))
                                 blks)

                          :else
                          (recur (conj (rest call-stk) [u par rest-nbrs])
                                 edge-stk tm ds lw blks)))
                      ;; Finished exploring u: propagate low[u] to parent and pop block if low[u] >= disc[par]
                      (let [rest-call (rest call-stk)]
                        (if (= par ::no-parent)
                          (recur rest-call edge-stk tm ds lw blks)
                          (let [low-u    (long (get lw u))
                                disc-par (long (get ds par))
                                lw'      (update lw par min low-u)]
                            (if (>= low-u disc-par)
                              (let [[estk' vset] (pop-component-vertices edge-stk [par u])]
                                (recur rest-call estk' tm ds lw' (conj! blks vset)))
                              (recur rest-call edge-stk tm ds lw' blks))))))
                    [tm ds lw blks]))]
            (recur (rest remaining) (long tm) ds lw blks)))
        (persistent! blocks)))))

(defn block-cut-tree
  "Constructs the block-cut tree (forest for disconnected graphs) of undirected
   graph `g`.

   The tree is a bipartite undirected `Graph` whose nodes are:
   - `[:block i]` with data equal to the `i`-th biconnected component vertex set
   - `[:cut v]` with data equal to articulation point `v`

   An undirected edge connects `[:cut v]` and `[:block i]` whenever articulation
   point `v` belongs to block `i`.

   Returns `{:tree <Graph>, :blocks [#{...} ...], :cut-vertices #{...}}`.
   Throws if `g` is directed.
   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (let [blocks   (biconnected-components g)
        counts   (reduce (fn [acc b]
                           (reduce (fn [m v] (assoc m v (inc (long (get m v 0)))))
                                   acc
                                   b))
                         {}
                         blocks)
        cuts     (reduce-kv (fn [acc v c]
                              (if (>= (long c) 2) (conj acc v) acc))
                            #{}
                            counts)
        t0       (reduce-kv (fn [gr idx b]
                              (model/add-node gr [:block idx] b))
                            (model/undirected)
                            blocks)
        t1       (reduce (fn [gr v]
                           (model/add-node gr [:cut v] v))
                         t0
                         cuts)
        tree     (reduce-kv (fn [gr idx b]
                              (reduce (fn [gr2 v]
                                        (if (contains? cuts v)
                                          (model/add-edge gr2 [:cut v] [:block idx] 1)
                                          gr2))
                                      gr
                                      b))
                            t1
                            blocks)]
    {:tree         tree
     :blocks       blocks
     :cut-vertices cuts}))
