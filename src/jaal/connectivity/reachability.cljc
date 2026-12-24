(ns jaal.connectivity.reachability
  "Exact and HyperLogLog-approximate node reachability (ancestor/descendant
   counting) for directed and undirected graphs.

   - `counts`: Exact counts via reverse-topological DP on DAGs or SCC
     condensation DAG for cyclic graphs. O(V * (V + E)) time, O(V^2) space.
   - `counts-estimate`: Approximate counts via `jaal.internal.hll` (~3.25%
     standard error) with O(V) fixed-sketch space."
  (:require [clojure.set :as set]
            [jaal.connectivity.scc :as scc]
            [jaal.csr :as csr]
            [jaal.dag :as dag]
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
  (if (csr/csr? g)
    (if (= direction :descendants)
      #(csr/successor-ids g %)
      (let [bi (csr/ensure-bidirectional g)]
        #(csr/predecessor-ids bi %)))
    (let [adj (if (= direction :descendants) (:out-edges g) (:in-edges g))]
      #(keys (get adj %)))))

(defn- build-condensation
  "Builds the SCC condensation graph of `g`, returning `{:dag graph, :node->scc map}`."
  [g]
  (let [{:keys [dag node->scc]} (scc/condensation g)]
    {:dag (dag/to-graph dag) :node->scc node->scc}))

(defn- solve-acyclic-exact
  [g sorted direction]
  (let [order (if (= direction :descendants) (rseq sorted) sorted)
        rel   (related-fn g direction)
        sets  (reduce (fn [acc u]
                        (let [nbrs      (rel u)
                              reachable (reduce (fn [s v] (set/union s (get acc v #{})))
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
  (let [is-csr? (csr/csr? g)]
    (if (if is-csr? (zero? (:n g)) (empty? (:nodes g)))
      {}
      (if-let [sorted (when (if is-csr? (csr/directed? g) (model/directed? g))
                        (tsort/topological-sort g))]
        (solve-acyclic-exact g sorted direction)
        (let [{:keys [dag node->scc]} (build-condensation g)
              sorted-sccs (tsort/topological-sort dag)
              order       (if (= direction :descendants) (rseq sorted-sccs) sorted-sccs)
              rel         (related-fn dag direction)
              scc-reach   (reduce (fn [acc sid]
                                    (let [nbrs (rel sid)
                                          rset (reduce (fn [s c] (set/union s (get acc c #{})))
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
                  (if is-csr? (csr/nodes g) (keys (:nodes g)))))))))

(defn counts-estimate
  "Estimates the number of reachable other nodes (`:descendants` or `:ancestors`)
   for every node in `g` using HyperLogLog sketches (O(V) space, ~3.25% error).

   Returns `{node-id estimated-count}` (excluding the node itself)."
  [g direction]
  (validate-direction! direction)
  (let [is-csr? (csr/csr? g)]
    (if (if is-csr? (zero? (:n g)) (empty? (:nodes g)))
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
                (if is-csr? (csr/nodes g) (keys (:nodes g))))))))
