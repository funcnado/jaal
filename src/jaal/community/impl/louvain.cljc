(ns ^:no-doc jaal.community.impl.louvain
  "Louvain hierarchical modularity-optimization community detection algorithm
   (Blondel et al. 2008).

   Alternates between:
   1. Local modularity-maximizing node moves
   2. Supernode graph aggregation (preserving internal self-loop weights)"
  (:require [jaal.community.metrics :as metrics]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

(defn- build-weighted-adj
  "Builds symmetric adjacency `{u {v w}}` where self-loops carry weight `2 * w`
   so `deg(u) = sum(vals (adj u))` and `2m = sum(degs)` are exact invariants
   across supernode aggregation."
  [g weight-fn]
  (let [undir? (model/undirected? g)]
    (reduce-kv (fn [m u _]
                 (let [out-m (reduce-kv (fn [acc v w]
                                          (let [wf (weight-fn w)]
                                            (assoc acc v (if (= u v) (* 2.0 wf) wf))))
                                        {}
                                        (get-in g [:out-edges u]))
                       full  (if undir?
                               out-m
                               (reduce-kv (fn [acc v w]
                                            (if (= u v)
                                              acc
                                              (update acc v (fnil + 0.0) (weight-fn w))))
                                          out-m
                                          (get-in g [:in-edges u])))]
                   (assoc m u full)))
               {}
               (:nodes g))))

(defn- local-move-phase
  "Phase 1: repeatedly moves nodes to neighboring communities with maximum
   positive modularity gain until local convergence.
   Returns `[assignments improved? rng-state]`."
  [adj two-m gamma min-gain max-iters init-asgn st]
  (let [nodes    (vec (keys adj))
        degs     (reduce-kv (fn [m u nbrs] (assoc m u (reduce + 0.0 (vals nbrs)))) {} adj)
        init-tot (reduce-kv (fn [m u c] (update m c (fnil + 0.0) (get degs u))) {} init-asgn)]
    (loop [iter      0
           asgn      init-asgn
           comm-tot  init-tot
           any-moved false
           s         st]
      (if (>= iter max-iters)
        [asgn any-moved s]
        (let [[order s1] (rng/shuffle s nodes)
              [asgn' tot' moved?]
              (reduce
               (fn [[am tm mv?] u]
                 (let [ku     (get degs u)
                       cur-c  (get am u)
                       nbrs   (get adj u)
                       ;; Sum edge weights from u (excluding u itself) to each neighbor community
                       c-wts  (reduce-kv (fn [acc v w]
                                           (if (= u v)
                                             acc
                                             (update acc (get am v) (fnil + 0.0) w)))
                                         {}
                                         nbrs)
                       ;; Temporarily remove u from cur-c
                       tot-cur-without (- (get tm cur-c 0.0) ku)
                       k-u-cur         (get c-wts cur-c 0.0)
                       ;; Gain of re-entering cur-c
                       cur-score       (- k-u-cur (* gamma (/ (* tot-cur-without ku) two-m)))
                       ;; Evaluate candidate neighbor communities
                       [best-c _best-delta]
                       (reduce-kv
                        (fn [[_bc bd :as best] cand-c k-u-cand]
                          (if (= cand-c cur-c)
                            best
                            (let [tot-cand (get tm cand-c 0.0)
                                  sc       (- k-u-cand (* gamma (/ (* tot-cand ku) two-m)))
                                  delta-q  (/ (* 2.0 (- sc cur-score)) two-m)]
                              (if (> delta-q bd) [cand-c delta-q] best))))
                        [cur-c min-gain]
                        c-wts)]
                   (if (not= best-c cur-c)
                     [(assoc am u best-c)
                      (-> tm
                          (assoc cur-c tot-cur-without)
                          (update best-c (fnil + 0.0) ku))
                      true]
                     [am tm mv?])))
               [asgn comm-tot false]
               order)]
          (if-not moved?
            [asgn' any-moved s1]
            (recur (inc iter) asgn' tot' true s1)))))))

(defn- aggregate-adj
  "Phase 2: collapses `adj` according to `asgn` (`{u cid}`) into supernode
   adjacency `{cid {cid2 sum-weight}}`."
  [adj asgn]
  (let [base (reduce (fn [m cid] (assoc m cid {})) {} (vals asgn))]
    (reduce-kv (fn [acc u nbrs]
                 (let [cu (get asgn u)]
                   (reduce-kv (fn [a v w]
                                (let [cv (get asgn v)]
                                  (update-in a [cu cv] (fnil + 0.0) w)))
                              acc
                              nbrs)))
               base
               adj)))

(defn- compose-assignments
  "Maps original nodes through level-partition `super-asgn`."
  [orig-asgn super-asgn]
  (reduce-kv (fn [m u c] (assoc m u (get super-asgn c))) {} orig-asgn))

(defn detect-hierarchical
  "Runs full hierarchical Louvain community detection, returning
   `{:levels [level-0-result ... final-result]}`."
  ([g] (detect-hierarchical g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))]
     (if (empty? nodes)
       {:levels [(metrics/normalize-partition {})]}
       (let [gamma     (double (get opts :resolution 1.0))
             min-gain  (double (get opts :min-gain 1e-7))
             max-iters (get opts :max-iterations 100)
             weight-fn (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
             adj0      (build-weighted-adj g weight-fn)
             two-m     (reduce (fn [s nbrs] (+ s (reduce + 0.0 (vals nbrs)))) 0.0 (vals adj0))]
         (if (<= two-m 0.0)
           {:levels [(metrics/normalize-partition (zipmap nodes (range)))]}
           (loop [cur-adj   adj0
                  orig-asgn (zipmap nodes nodes)
                  levels    []
                  st        (init-rng opts)]
             (let [cur-nodes (keys cur-adj)
                   init-lvl  (zipmap cur-nodes (range))
                   [lvl-asgn moved? st'] (local-move-phase cur-adj two-m gamma min-gain max-iters init-lvl st)
                   norm-lvl  (:assignments (metrics/normalize-partition lvl-asgn))
                   new-orig  (compose-assignments orig-asgn norm-lvl)
                   res       (metrics/normalize-partition new-orig)
                   levels'   (conj levels res)]
               (if (or (not moved?) (= (count (set (vals norm-lvl))) (count cur-nodes)))
                 {:levels levels'}
                 (recur (aggregate-adj cur-adj norm-lvl) new-orig levels' st'))))))))))

(defn detect
  "Detects communities using the Louvain modularity-optimization algorithm.

   `opts` (optional map):
   - `:resolution`     — resolution parameter `gamma` (default `1.0`)
   - `:min-gain`       — minimum modularity gain to accept a move (default `1e-7`)
   - `:max-iterations` — per-phase local move limit (default `100`)
   - `:seed`           — optional integer seed for deterministic execution
   - `:weight-fn`      — edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`."
  ([g] (detect g {}))
  ([g opts]
   (peek (:levels (detect-hierarchical g opts)))))
