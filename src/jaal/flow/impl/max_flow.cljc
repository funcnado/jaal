(ns ^:no-doc jaal.flow.impl.max-flow
  "Maximum Flow algorithms (Edmonds-Karp, Dinic's, and Push-Relabel) plus
   s-t minimum cut extraction.

   Works on directed and undirected graphs with non-negative numeric capacities."
  (:require [jaal.internal.queue :as q]
            [jaal.model :as model]))

;; =============================================================================
;; Residual Network Helpers
;; =============================================================================

(defn- init-residual
  "Builds initial residual capacity map `{u {v cap}}` from `g`, ignoring
   self-loops and non-positive capacities."
  [g zero cmp]
  (reduce-kv
   (fn [acc u nbrs]
     (reduce-kv (fn [a v cap]
                  (if (and (not= u v) (pos? (cmp cap zero)))
                    (assoc-in a [u v] cap)
                    a))
                acc
                nbrs))
   {}
   (:out-edges g)))

(defn- add-residual
  [res u v delta zero add cmp]
  (let [cur (get-in res [u v] zero)
        nxt (add cur delta)]
    (if (pos? (cmp nxt zero))
      (assoc-in res [u v] nxt)
      (if-let [inner (get res u)]
        (let [inner' (dissoc inner v)]
          (if (seq inner')
            (assoc res u inner')
            (dissoc res u)))
        res))))

(defn- push-edge-flow
  [res u v flow zero add sub cmp]
  (-> res
      (add-residual u v (sub zero flow) zero add cmp)
      (add-residual v u flow zero add cmp)))

(defn- residual->graph
  [orig-g res]
  (let [g0 (model/->Graph :directed (:nodes orig-g) {} {})]
    (reduce-kv (fn [acc u nbrs]
                 (reduce-kv (fn [a v cap]
                              (model/add-edge a u v cap))
                            acc
                            nbrs))
               g0
               res)))

(defn- make-result
  [orig-g res total-flow source sink algo]
  {:max-flow       total-flow
   :residual-graph (residual->graph orig-g res)
   :source         source
   :sink           sink
   :algorithm      algo})

;; =============================================================================
;; Edmonds-Karp: O(V * E^2)
;; =============================================================================

(defn- bfs-augmenting-path
  [res source sink zero cmp]
  (loop [frontier (q/enqueue q/empty-queue [source ::inf])
         parents  {source ::root}]
    (when-let [[[u flow] rest-q] (q/dequeue frontier)]
      (if (= u sink)
        {:parents parents :bottleneck flow}
        (let [[q' p' hit]
              (reduce-kv
               (fn [[q-acc par-acc found] v cap]
                 (if (some? found)
                   (reduced [q-acc par-acc found])
                   (if (or (contains? par-acc v) (not (pos? (cmp cap zero))))
                     [q-acc par-acc nil]
                     (let [bn   (if (or (= ::inf flow) (neg? (cmp cap flow))) cap flow)
                           par' (assoc par-acc v u)]
                       (if (= v sink)
                         (reduced [q-acc par' {:parents par' :bottleneck bn}])
                         [(q/enqueue q-acc [v bn]) par' nil])))))
               [rest-q parents nil]
               (get res u {}))]
          (if (some? hit)
            hit
            (recur q' p')))))))

(defn edmonds-karp
  "Computes maximum flow from `source` to `sink` using Edmonds-Karp (BFS
   shortest augmenting paths).

   `opts` (optional map): `:zero` (0), `:add` (+), `:subtract` (-), `:compare` (`compare`).
   Returns `{:max-flow val, :residual-graph g-res, :source s, :sink t, :algorithm :edmonds-karp}`.

   Time complexity: O(V * E^2). Space complexity: O(V + E)."
  ([g source sink]
   (edmonds-karp g source sink {}))
  ([g source sink opts]
   (let [zero (get opts :zero 0)
         add  (get opts :add +)
         sub  (get opts :subtract -)
         cmp  (get opts :compare compare)
         res0 (init-residual g zero cmp)]
     (if (or (= source sink)
             (not (model/has-node? g source))
             (not (model/has-node? g sink)))
       (make-result g res0 zero source sink :edmonds-karp)
       (loop [res   res0
              total zero]
         (if-let [{:keys [parents bottleneck]} (bfs-augmenting-path res source sink zero cmp)]
           (let [res' (loop [v sink
                             r res]
                        (if (= v source)
                          r
                          (let [u (get parents v)]
                            (recur u (push-edge-flow r u v bottleneck zero add sub cmp)))))]
             (recur res' (add total bottleneck)))
           (make-result g res total source sink :edmonds-karp)))))))

;; =============================================================================
;; Dinic's Algorithm: O(V^2 * E)
;; =============================================================================

(defn- build-level-graph
  [res source sink zero cmp]
  (loop [frontier (q/enqueue q/empty-queue source)
         levels   {source 0}]
    (if-let [[u rest-q] (q/dequeue frontier)]
      (let [du (get levels u)
            [q' lv']
            (reduce-kv (fn [[q-acc lv] v cap]
                         (if (or (contains? lv v) (not (pos? (cmp cap zero))))
                           [q-acc lv]
                           [(q/enqueue q-acc v) (assoc lv v (inc du))]))
                       [rest-q levels]
                       (get res u {}))]
        (recur q' lv'))
      (when (contains? levels sink)
        levels))))

(defn- dinic-dfs
  "Pushes blocking flow along level graph with current-arc pruning (`ptrs`).
   Returns `[pushed res' ptrs']`."
  [res levels ptrs u sink pushed-limit zero add sub cmp]
  (if (= u sink)
    [pushed-limit res ptrs]
    (let [du    (get levels u)
          nbrs  (vec (keys (get res u {})))
          n     (count nbrs)]
      (loop [idx (get ptrs u 0)
             r   res
             p   ptrs]
        (if (>= idx n)
          [zero r (assoc p u n)]
          (let [v   (nth nbrs idx)
                cap (get-in r [u v] zero)]
            (if (and (= (get levels v) (inc du))
                     (pos? (cmp cap zero)))
              (let [limit         (if (or (= ::inf pushed-limit)
                                          (neg? (cmp cap pushed-limit)))
                                    cap
                                    pushed-limit)
                    [tr r1 p1]    (dinic-dfs r levels (assoc p u idx) v sink limit zero add sub cmp)]
                (if (pos? (cmp tr zero))
                  [tr (push-edge-flow r1 u v tr zero add sub cmp) p1]
                  (recur (inc idx) r1 (assoc p1 u (inc idx)))))
              (recur (inc idx) r (assoc p u (inc idx))))))))))

(defn- make-ints
  [n]
  #?(:clj  (int-array n)
     :cljs (js/Int32Array. n)))

(defn- make-doubles
  [n]
  #?(:clj  (double-array n)
     :cljs (js/Float64Array. n)))

(defn- dinic-numeric-fast
  "Flat-array Dinic's max-flow for default numeric capacities.
   Returns `nil` if any non-numeric or rational capacity is encountered so the
   caller can fall back to the generic algebraic path."
  [g source sink]
  (let [nodes     (vec (keys (:nodes g)))
        n         (count nodes)
        out-edges (:out-edges g)
        node->idx (loop [i 0 m (transient {})]
                    (if (< i n)
                      (recur (inc i) (assoc! m (nth nodes i) i))
                      (persistent! m)))
        s-idx     (int (get node->idx source))
        t-idx     (int (get node->idx sink))
        ;; First pass: validate numeric capacities & count positive non-loop arcs
        [m all-int? ok?]
        (reduce-kv
         (fn [[cnt int? valid?] u nbrs]
           (if-not valid?
             (reduced [cnt int? false])
             (reduce-kv
              (fn [[c i? v?] v w]
                (cond
                  (= u v) [c i? v?]
                  (or (not (number? w)) #?(:clj (ratio? w) :cljs false)) (reduced [c i? false])
                  (pos? (double w)) [(inc c) (and i? (integer? w)) true]
                  :else [c i? v?]))
              [cnt int? valid?]
              nbrs)))
         [0 true true]
         out-edges)]
    (when ok?
      (let [num-arcs (* 2 m)
            #?(:clj ^ints head :cljs head)   (make-ints n)
            #?(:clj ^ints to :cljs to)       (make-ints num-arcs)
            #?(:clj ^ints nxt :cljs nxt)     (make-ints num-arcs)
            #?(:clj ^doubles cap :cljs cap)  (make-doubles num-arcs)
            #?(:clj ^ints level :cljs level) (make-ints n)
            #?(:clj ^ints ptr :cljs ptr)     (make-ints n)
            #?(:clj ^ints q-arr :cljs q-arr) (make-ints n)]
        (loop [i 0]
          (when (< i n)
            (aset head i (int -1))
            (recur (inc i))))
        ;; Populate forward (even) and reverse (odd) arcs
        (reduce-kv
         (fn [ei u nbrs]
           (let [ui (int (get node->idx u))]
             (reduce-kv
              (fn [e-idx v w]
                (if (and (not= u v) (pos? (double w)))
                  (let [vi (int (get node->idx v))
                        e0 (int e-idx)
                        e1 (int (inc e0))]
                    (aset to e0 vi)
                    (aset cap e0 (double w))
                    (aset nxt e0 (aget head ui))
                    (aset head ui e0)
                    (aset to e1 ui)
                    (aset cap e1 0.0)
                    (aset nxt e1 (aget head vi))
                    (aset head vi e1)
                    (+ e0 2))
                  e-idx))
              ei
              nbrs)))
         0
         out-edges)
        (letfn [(bfs! []
                  (loop [i 0]
                    (when (< i n)
                      (aset level i (int -1))
                      (recur (inc i))))
                  (aset level s-idx (int 0))
                  (aset q-arr 0 s-idx)
                  (loop [qh 0 qt 1]
                    (if (< qh qt)
                      (let [u   (aget q-arr qh)
                            du1 (int (inc (aget level u)))
                            qt' (loop [e (aget head u) tail qt]
                                  (if (= e -1)
                                    tail
                                    (let [v (aget to e)]
                                      (if (and (= (aget level v) -1)
                                               (pos? (aget cap e)))
                                        (do
                                          (aset level v du1)
                                          (aset q-arr tail v)
                                          (recur (aget nxt e) (inc tail)))
                                        (recur (aget nxt e) tail)))))]
                        (recur (inc qh) (long qt')))
                      (not= (aget level t-idx) -1))))
                (dfs! [u pushed]
                  (if (or (== u t-idx) (<= pushed 0.0))
                    pushed
                    (let [du1 (inc (aget level u))]
                      (loop [e (aget ptr u)]
                        (if (== e -1)
                          0.0
                          (let [v (aget to e)
                                c (aget cap e)]
                            (if (and (== (aget level v) du1) (pos? c))
                              (let [tr (dfs! v (if (< c pushed) c pushed))]
                                (if (pos? tr)
                                  (do
                                    (aset cap e (- c tr))
                                    (let [re (bit-xor e 1)]
                                      (aset cap re (+ (aget cap re) tr)))
                                    tr)
                                  (let [ne (aget nxt e)]
                                    (aset ptr u ne)
                                    (recur ne))))
                              (let [ne (aget nxt e)]
                                (aset ptr u ne)
                                (recur ne)))))))))]
          (let [inf     #?(:clj Double/POSITIVE_INFINITY :cljs js/Infinity)
                total-d
                (loop [total 0.0]
                  (if-not (bfs!)
                    total
                    (do
                      (loop [i 0]
                        (when (< i n)
                          (aset ptr i (aget head i))
                          (recur (inc i))))
                      (let [phase-flow
                            (loop [pf 0.0]
                              (let [pushed (dfs! s-idx inf)]
                                (if (pos? pushed)
                                  (recur (+ pf pushed))
                                  pf)))]
                        (recur (+ total phase-flow))))))
                ;; Reconstruct residual graph once from final positive capacities
                res-g
                (loop [u 0 g-acc (model/->Graph :directed (:nodes g) {} {})]
                  (if (< u n)
                    (let [unode (nth nodes u)
                          g'    (loop [e (aget head u) ga g-acc]
                                  (if (= e -1)
                                    ga
                                    (let [c (aget cap e)]
                                      (if (pos? c)
                                        (let [vnode (nth nodes (aget to e))
                                              val   (if all-int? (long c) c)]
                                          (recur (aget nxt e)
                                                 (model/add-edge-with-combine ga unode vnode val +)))
                                        (recur (aget nxt e) ga)))))]
                      (recur (inc u) g'))
                    g-acc))]
            {:max-flow       (if all-int? (long total-d) total-d)
             :residual-graph res-g
             :source         source
             :sink           sink
             :algorithm      :dinic}))))))

(defn- dinic-generic
  [g source sink zero add sub cmp]
  (let [res0 (init-residual g zero cmp)]
    (loop [res   res0
           total zero]
      (if-let [levels (build-level-graph res source sink zero cmp)]
        (let [[res' total']
              (loop [r   res
                     p   {}
                     tot total]
                (let [[pushed r1 p1] (dinic-dfs r levels p source sink ::inf zero add sub cmp)]
                  (if (pos? (cmp pushed zero))
                    (recur r1 p1 (add tot pushed))
                    [r1 tot])))]
          (recur res' total'))
        (make-result g res total source sink :dinic)))))

(defn dinic
  "Computes maximum flow from `source` to `sink` using Dinic's algorithm
   (BFS level graphs + DFS blocking flow with current-arc optimization).

   `opts` (optional map): `:zero` (0), `:add` (+), `:subtract` (-), `:compare` (`compare`).
   Returns `{:max-flow val, :residual-graph g-res, :source s, :sink t, :algorithm :dinic}`.

   Time complexity: O(V^2 * E). Space complexity: O(V + E)."
  ([g source sink]
   (dinic g source sink {}))
  ([g source sink opts]
   (let [zero (get opts :zero 0)
         add  (get opts :add +)
         sub  (get opts :subtract -)
         cmp  (get opts :compare compare)]
     (cond
       (or (= source sink)
           (not (model/has-node? g source))
           (not (model/has-node? g sink)))
       (make-result g (init-residual g zero cmp) zero source sink :dinic)

       (and (number? zero) (zero? zero) (= add +) (= sub -) (= cmp compare))
       (or (dinic-numeric-fast g source sink)
           (dinic-generic g source sink zero add sub cmp))

       :else
       (dinic-generic g source sink zero add sub cmp)))))

;; =============================================================================
;; Push-Relabel (FIFO Preflow-Push): O(V^3)
;; =============================================================================

(defn push-relabel
  "Computes maximum flow from `source` to `sink` using FIFO Push-Relabel
   (preflow-push).

   `opts` (optional map): `:zero` (0), `:add` (+), `:subtract` (-), `:compare` (`compare`).
   Returns `{:max-flow val, :residual-graph g-res, :source s, :sink t, :algorithm :push-relabel}`."
  ([g source sink]
   (push-relabel g source sink {}))
  ([g source sink opts]
   (let [zero (get opts :zero 0)
         add  (get opts :add +)
         sub  (get opts :subtract -)
         cmp  (get opts :compare compare)
         res0 (init-residual g zero cmp)]
     (if (or (= source sink)
             (not (model/has-node? g source))
             (not (model/has-node? g sink)))
       (make-result g res0 zero source sink :push-relabel)
       (let [n         (model/order g)
             heights0  (assoc (zipmap (keys (:nodes g)) (repeat 0)) source n)
             ;; Saturate all outgoing edges from source
             [res1 excess1 active-q1 in-q1]
             (reduce-kv (fn [[r ex aq iq] v cap]
                          (if (pos? (cmp cap zero))
                            (let [r'  (push-edge-flow r source v cap zero add sub cmp)
                                  ex' (-> ex
                                          (update source (fnil sub zero) cap)
                                          (update v (fnil add zero) cap))
                                  act (and (not= v source) (not= v sink) (not (contains? iq v)))]
                              [r' ex' (if act (q/enqueue aq v) aq) (if act (conj iq v) iq)])
                            [r ex aq iq]))
                        [res0 {} q/empty-queue #{}]
                        (get res0 source {}))]
         (loop [res    res1
                excess excess1
                height heights0
                aq     active-q1
                iq     in-q1]
           (if-let [[u rest-q] (q/dequeue aq)]
             (let [iq0 (disj iq u)
                   eu  (get excess u zero)]
               (if-not (pos? (cmp eu zero))
                 (recur res excess height rest-q iq0)
                 ;; Discharge u until excess[u] == 0
                 (let [[res' ex' h' aq' iq']
                       (loop [r   res
                              ex  excess
                              h   height
                              q1  rest-q
                              in1 iq0]
                         (let [cur-ex (get ex u zero)]
                           (if-not (pos? (cmp cur-ex zero))
                             [r ex h q1 in1]
                             (let [hu (get h u 0)
                                   ;; Try pushing to an admissible neighbor (h[u] == h[v] + 1)
                                   adm (some (fn [[v cap]]
                                               (when (and (pos? (cmp cap zero))
                                                          (= hu (inc (get h v 0))))
                                                 [v cap]))
                                             (get r u {}))]
                               (if-let [[v cap] adm]
                                 (let [delta (if (neg? (cmp cur-ex cap)) cur-ex cap)
                                       r'    (push-edge-flow r u v delta zero add sub cmp)
                                       ex'   (-> ex
                                                 (assoc u (sub cur-ex delta))
                                                 (assoc v (add (get ex v zero) delta)))
                                       act?  (and (not= v source)
                                                  (not= v sink)
                                                  (not (contains? in1 v))
                                                  (pos? (cmp (get ex' v zero) zero)))]
                                   (recur r' ex' h
                                          (if act? (q/enqueue q1 v) q1)
                                          (if act? (conj in1 v) in1)))
                                 ;; Relabel u to 1 + min height of residual neighbors
                                 (let [min-h (reduce-kv (fn [mh v cap]
                                                          (if (pos? (cmp cap zero))
                                                            (let [hv (get h v 0)]
                                                              (if (or (nil? mh) (< hv mh)) hv mh))
                                                            mh))
                                                        nil
                                                        (get r u {}))]
                                   (if (nil? min-h)
                                     [r ex h q1 in1]
                                     (recur r ex (assoc h u (inc min-h)) q1 in1))))))))]
                   (recur res' ex' h' aq' iq'))))
             (make-result g res (get excess sink zero) source sink :push-relabel))))))))

;; =============================================================================
;; Unified Entry Point & Min-Cut Extraction
;; =============================================================================

(defn max-flow
  "Computes maximum flow from `source` to `sink` in `g`.

   `opts` (optional map):
   - `:algorithm` — `:dinic` (default), `:edmonds-karp`, or `:push-relabel`
   - `:zero`, `:add`, `:subtract`, `:compare` — custom weight algebra"
  ([g source sink]
   (max-flow g source sink {}))
  ([g source sink opts]
   (case (get opts :algorithm :dinic)
     :dinic        (dinic g source sink opts)
     :edmonds-karp (edmonds-karp g source sink opts)
     :push-relabel (push-relabel g source sink opts)
     (throw (ex-info (str "Unknown max-flow algorithm: " (pr-str (:algorithm opts)))
                     {:algorithm (:algorithm opts)})))))

(defn extract-min-cut
  "Extracts the s-t minimum cut partition from a `max-flow` result map.
   Returns `{:cut-value max-flow, :source-side #{...}, :sink-side #{...}}`."
  [{:keys [max-flow residual-graph source]}]
  (let [all-nodes   (set (keys (:nodes residual-graph)))
        out         (:out-edges residual-graph)
        source-side (if (contains? all-nodes source)
                      (loop [frontier (q/enqueue q/empty-queue source)
                             visited  #{source}]
                        (if-let [[u rest-q] (q/dequeue frontier)]
                          (let [[q' v'] (reduce (fn [[qa va] v]
                                                  (if (contains? va v)
                                                    [qa va]
                                                    [(q/enqueue qa v) (conj va v)]))
                                                [rest-q visited]
                                                (keys (get out u)))]
                            (recur q' v'))
                          visited))
                      #{})
        sink-side   (reduce disj all-nodes source-side)]
    {:cut-value   max-flow
     :source-side source-side
     :sink-side   sink-side}))
