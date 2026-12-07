(ns jaal.community.leiden
  "Leiden community detection algorithm (Traag, Waltman & van Eck 2019).

   Improves on Louvain with a refinement phase between local moving and graph
   aggregation, guaranteeing that every detected community is internally
   connected."
  (:require [jaal.community.metrics :as metrics]
            [jaal.internal.queue :as q]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

(defn- build-weighted-adj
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

;; =============================================================================
;; Phase 1: Fast Local Moving (Queue-Driven)
;; =============================================================================

(defn- fast-local-move
  "Queue-based fast local moving (Leiden Phase 1). Only re-visits neighbors
   of moved nodes that belong to different communities."
  [adj degs two-m gamma min-gain init-asgn st]
  (let [[order st1] (rng/shuffle st (vec (keys adj)))
        init-tot    (reduce-kv (fn [m u c] (update m c (fnil + 0.0) (get degs u))) {} init-asgn)]
    (loop [frontier (reduce q/enqueue q/empty-queue order)
           in-q     (set order)
           asgn     init-asgn
           comm-tot init-tot
           moved?   false]
      (if-let [[u rest-q] (q/dequeue frontier)]
        (let [in-q0           (disj in-q u)
              ku              (get degs u)
              cur-c           (get asgn u)
              nbrs            (get adj u)
              c-wts           (reduce-kv (fn [acc v w]
                                           (if (= u v) acc (update acc (get asgn v) (fnil + 0.0) w)))
                                         {}
                                         nbrs)
              tot-cur-without (- (get comm-tot cur-c 0.0) ku)
              k-u-cur         (get c-wts cur-c 0.0)
              cur-score       (- k-u-cur (* gamma (/ (* tot-cur-without ku) two-m)))
              [best-c _]      (reduce-kv
                               (fn [[bc bd :as best] cand-c k-u-cand]
                                 (if (= cand-c cur-c)
                                   best
                                   (let [tot-cand (get comm-tot cand-c 0.0)
                                         sc       (- k-u-cand (* gamma (/ (* tot-cand ku) two-m)))
                                         delta-q  (/ (* 2.0 (- sc cur-score)) two-m)]
                                     (if (> delta-q bd) [cand-c delta-q] best))))
                               [cur-c min-gain]
                               c-wts)]
          (if (not= best-c cur-c)
            (let [asgn'   (assoc asgn u best-c)
                  tot'    (-> comm-tot
                              (assoc cur-c tot-cur-without)
                              (update best-c (fnil + 0.0) ku))
                  [q' iq'] (reduce-kv (fn [[qa iqa] v _]
                                        (if (and (not= v u)
                                                 (not= (get asgn' v) best-c)
                                                 (not (contains? iqa v)))
                                          [(q/enqueue qa v) (conj iqa v)]
                                          [qa iqa]))
                                      [rest-q in-q0]
                                      nbrs)]
              (recur q' iq' asgn' tot' true))
            (recur rest-q in-q0 asgn comm-tot moved?)))
        [asgn moved? st1]))))

;; =============================================================================
;; Phase 2: Refinement (Guarantees Connected Communities)
;; =============================================================================

(defn- refine-subset
  "Refines a single coarse community `subset` into well-connected sub-communities."
  [adj degs two-m gamma subset start-cid st]
  (let [s-set    (set subset)
        vol-s    (reduce (fn [acc u] (+ acc (get degs u))) 0.0 subset)
        [order st1] (rng/shuffle st (vec subset))
        init-ref (into {} (map-indexed (fn [i u] [u (+ start-cid i)]) order))
        init-vol (into {} (map-indexed (fn [i u] [(+ start-cid i) (get degs u)]) order))
        init-cnt (into {} (map-indexed (fn [i _] [(+ start-cid i) 1]) order))
        ;; Well-connectedness of node u inside S
        well-conn-node?
        (fn [u]
          (let [ku     (get degs u)
                w-in-s (reduce-kv (fn [acc v w]
                                    (if (and (not= v u) (contains? s-set v)) (+ acc w) acc))
                                  0.0
                                  (get adj u))]
            (>= w-in-s (* gamma (/ (* ku (- vol-s ku)) two-m)))))]
    (let [[ref-asgn _ _]
          (reduce
           (fn [[rm vm cm :as state] u]
             (let [cu (get rm u)]
               ;; Only consider singleton refined communities that are well-connected in S
               (if (and (= 1 (get cm cu)) (well-conn-node? u))
                 (let [ku      (get degs u)
                       ;; Candidate neighboring refined communities T inside S with positive edge weight
                       c-wts   (reduce-kv (fn [acc v w]
                                            (if (and (not= v u) (contains? s-set v))
                                              (update acc (get rm v) (fnil + 0.0) w)
                                              acc))
                                          {}
                                          (get adj u))
                       [best-c _]
                       (reduce-kv (fn [[bc bd :as best] tc w-u-t]
                                    (if (= tc cu)
                                      best
                                      (let [vt   (get vm tc 0.0)
                                            gain (- w-u-t (* gamma (/ (* ku vt) two-m)))]
                                        (if (> gain bd) [tc gain] best))))
                                  [cu 0.0]
                                  c-wts)]
                   (if (not= best-c cu)
                     [(assoc rm u best-c)
                      (-> vm (dissoc cu) (update best-c + ku))
                      (-> cm (dissoc cu) (update best-c inc))]
                     state))
                 state)))
           [init-ref init-vol init-cnt]
           order)]
      [ref-asgn (+ start-cid (count order)) st1])))

(defn- refine-partition
  [adj degs two-m gamma coarse-asgn st]
  (let [groups (reduce-kv (fn [m u c] (update m c (fnil conj []) u)) {} coarse-asgn)]
    (first
     (reduce (fn [[ref-acc next-cid s] subset]
               (let [[sub-ref next-cid' s'] (refine-subset adj degs two-m gamma subset next-cid s)]
                 [(merge ref-acc sub-ref) next-cid' s']))
             [{} 0 st]
             (vals groups)))))

;; =============================================================================
;; Phase 3: Aggregate & Connected-Component Final Guard
;; =============================================================================

(defn- aggregate-adj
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

(defn- split-disconnected-communities
  "Splits any community whose induced subgraph is disconnected into separate
   connected components (preserving Leiden's connectedness guarantee)."
  [adj asgn]
  (let [groups (reduce-kv (fn [m u c] (update m c (fnil conj #{}) u)) {} asgn)]
    (first
     (reduce (fn [[out-asgn next-id] nodes-set]
               (loop [rem nodes-set
                      oa  out-asgn
                      nid next-id]
                 (if (empty? rem)
                   [oa nid]
                   (let [start (first rem)
                         comp  (loop [fr  (q/enqueue q/empty-queue start)
                                      vis #{start}]
                                 (if-let [[u rq] (q/dequeue fr)]
                                   (let [[q' v'] (reduce-kv (fn [[qa va] nb _]
                                                              (if (and (contains? nodes-set nb)
                                                                       (not (contains? va nb)))
                                                                [(q/enqueue qa nb) (conj va nb)]
                                                                [qa va]))
                                                            [rq vis]
                                                            (get adj u))]
                                     (recur q' v'))
                                   vis))]
                     (recur (reduce disj rem comp)
                            (reduce (fn [m u] (assoc m u nid)) oa comp)
                            (inc nid))))))
             [{} 0]
             (vals groups)))))

(defn- compose-assignments
  [orig-asgn super-asgn]
  (reduce-kv (fn [m u c] (assoc m u (get super-asgn c))) {} orig-asgn))

(defn detect-hierarchical
  "Runs full hierarchical Leiden community detection, returning
   `{:levels [level-0-result ... final-result]}` where every community at every
   level is guaranteed internally connected."
  ([g] (detect-hierarchical g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))]
     (if (empty? nodes)
       {:levels [(metrics/normalize-partition {})]}
       (let [gamma      (double (get opts :resolution 1.0))
             min-gain   (double (get opts :min-gain 1e-7))
             max-levels (get opts :max-levels 50)
             weight-fn  (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
             adj0       (build-weighted-adj g weight-fn)
             two-m      (reduce (fn [s nbrs] (+ s (reduce + 0.0 (vals nbrs)))) 0.0 (vals adj0))]
         (if (<= two-m 0.0)
           {:levels [(metrics/normalize-partition (zipmap nodes (range)))]}
           (loop [lvl       0
                  cur-adj   adj0
                  cur-init  (zipmap nodes (range))
                  orig-asgn (zipmap nodes nodes)
                  levels    []
                  st        (init-rng opts)]
             (let [degs (reduce-kv (fn [m u nbrs] (assoc m u (reduce + 0.0 (vals nbrs)))) {} cur-adj)
                   [coarse _ st1] (fast-local-move cur-adj degs two-m gamma min-gain cur-init st)
                   coarse-norm    (:assignments (metrics/normalize-partition coarse))
                   orig-coarse    (split-disconnected-communities adj0 (compose-assignments orig-asgn coarse-norm))
                   res            (metrics/normalize-partition orig-coarse)
                   levels'        (conj levels res)
                   num-coarse     (count (set (vals coarse-norm)))]
               (if (or (>= lvl max-levels)
                       (= num-coarse (count cur-adj)))
                 {:levels levels'}
                 (let [ref-raw   (refine-partition cur-adj degs two-m gamma coarse-norm st1)
                       ref-norm  (:assignments (metrics/normalize-partition ref-raw))
                       num-ref   (count (set (vals ref-norm)))]
                   (if (= num-ref (count cur-adj))
                     {:levels levels'}
                     ;; Next level's nodes are refined communities, initialized with their coarse community!
                     (let [next-adj  (aggregate-adj cur-adj ref-norm)
                           next-init (reduce-kv (fn [m u rc] (assoc m rc (get coarse-norm u))) {} ref-norm)
                           next-orig (compose-assignments orig-asgn ref-norm)]
                       (recur (inc lvl) next-adj next-init next-orig levels' st1)))))))))))))

(defn detect
  "Detects communities using the Leiden algorithm (guaranteed connected
   communities).

   `opts` (optional map):
   - `:resolution` — resolution parameter `gamma` (default `1.0`)
   - `:min-gain`   — minimum modularity gain (default `1e-7`)
   - `:max-levels` — maximum aggregation hierarchy depth (default `50`)
   - `:seed`       — optional integer seed for reproducible execution
   - `:weight-fn`  — edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`."
  ([g] (detect g {}))
  ([g opts]
   (peek (:levels (detect-hierarchical g opts)))))
