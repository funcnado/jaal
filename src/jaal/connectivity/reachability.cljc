(ns jaal.connectivity.reachability
  "Exact and HyperLogLog-approximate node reachability (ancestor/descendant
   counting) for directed and undirected graphs.

   - `counts`: Exact counts via reverse-topological DP on DAGs or SCC
     condensation DAG for cyclic graphs. O(V * (V + E)) time, O(V^2) space.
   - `counts-estimate`: Approximate counts via `jaal.internal.hll` (~3.25%
     standard error) with O(V) fixed-sketch space."
  (:require [clojure.set :as cset]
            [jaal.connectivity.scc :as scc]
            [jaal.internal.hll :as hll]
            [jaal.model :as model]
            [jaal.traversal.sort :as tsort]))

(defn- validate-direction!
  [direction]
  (when-not (contains? #{:ancestors :descendants} direction)
    (throw (ex-info (str "Expected direction :ancestors or :descendants, got: "
                         (pr-str direction))
                    {:direction direction}))))

(defn- related-fn
  [g direction]
  (let [adj (if (= direction :descendants) (:out-edges g) (:in-edges g))]
    #(keys (get adj %))))

(defn- build-condensation
  "Builds the SCC condensation DAG of `g`, returning `{:dag dag, :node->scc map}`
   where each condensation node has data `{:nodes scc-vec, :size n}`."
  [g]
  (let [sccs      (scc/tarjan g)
        node->scc (reduce-kv (fn [m scc-id members]
                               (reduce (fn [m2 u] (assoc m2 u scc-id)) m members))
                             {}
                             sccs)
        dag0      (reduce-kv (fn [d scc-id members]
                               (model/add-node d scc-id {:nodes members
                                                         :size  (count members)}))
                             (model/directed)
                             sccs)
        dag       (reduce-kv (fn [d u nbrs]
                               (let [su (get node->scc u)]
                                 (reduce-kv (fn [d2 v _]
                                              (let [sv (get node->scc v)]
                                                (if (or (= su sv) (model/has-edge? d2 su sv))
                                                  d2
                                                  (model/add-edge d2 su sv 1))))
                                            d
                                            nbrs)))
                             dag0
                             (:out-edges g))]
    {:dag dag :node->scc node->scc}))

(defn- solve-acyclic-exact
  [g sorted direction]
  (let [order (if (= direction :descendants) (rseq sorted) sorted)
        rel   (related-fn g direction)
        sets  (reduce (fn [acc u]
                        (let [nbrs      (rel u)
                              reachable (reduce (fn [s v] (cset/union s (get acc v #{})))
                                                (set nbrs)
                                                nbrs)]
                          (assoc acc u reachable)))
                      {}
                      order)]
    (reduce-kv (fn [m u s] (assoc m u (count s))) {} sets)))

(defn counts
  "Computes the exact number of reachable other nodes (`:descendants` or
   `:ancestors`) for every node in `g`.

   Returns `{node-id count}` (excluding the node itself)."
  [g direction]
  (validate-direction! direction)
  (if (empty? (:nodes g))
    {}
    (if-let [sorted (when (model/directed? g)
                      (tsort/topological-sort g))]
      (solve-acyclic-exact g sorted direction)
      (let [{:keys [dag node->scc]} (build-condensation g)
            sorted-sccs (tsort/topological-sort dag)
            order       (if (= direction :descendants) (rseq sorted-sccs) sorted-sccs)
            rel         (related-fn dag direction)
            scc-reach   (reduce (fn [acc sid]
                                  (let [nbrs (rel sid)
                                        rset (reduce (fn [s c] (cset/union s (get acc c #{})))
                                                     (set nbrs)
                                                     nbrs)]
                                    (assoc acc sid rset)))
                                {}
                                order)
            cond-nodes  (:nodes dag)]
        (reduce (fn [acc u]
                  (let [sid     (get node->scc u)
                        my-size (:size (get cond-nodes sid))
                        others  (reduce (fn [cnt rsid]
                                          (+ cnt (:size (get cond-nodes rsid))))
                                        0
                                        (get scc-reach sid))]
                    (assoc acc u (+ others (dec my-size)))))
                {}
                (keys (:nodes g)))))))

(defn counts-estimate
  "Estimates the number of reachable other nodes (`:descendants` or `:ancestors`)
   for every node in `g` using HyperLogLog sketches (O(V) space, ~3.25% error).

   Returns `{node-id estimated-count}` (excluding the node itself)."
  [g direction]
  (validate-direction! direction)
  (if (empty? (:nodes g))
    {}
    (let [{:keys [dag node->scc]} (build-condensation g)
          sorted-sccs (tsort/topological-sort dag)
          order       (if (= direction :descendants) (rseq sorted-sccs) sorted-sccs)
          rel         (related-fn dag direction)
          base-hlls   (reduce-kv (fn [m sid {:keys [nodes]}]
                                   (assoc m sid (hll/add-all (hll/hll) nodes)))
                                 {}
                                 (:nodes dag))
          final-hlls  (reduce (fn [acc sid]
                                (let [merged (reduce (fn [h child]
                                                       (hll/merge h (get acc child (hll/hll))))
                                                     (get base-hlls sid)
                                                     (rel sid))]
                                  (assoc acc sid merged)))
                              {}
                              order)]
      (reduce (fn [acc u]
                (let [sid (get node->scc u)
                      est (hll/estimate (get final-hlls sid (hll/hll)))]
                  (assoc acc u (max 0 (dec est)))))
              {}
              (keys (:nodes g))))))
