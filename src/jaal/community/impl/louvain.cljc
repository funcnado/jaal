(ns ^:no-doc jaal.community.impl.louvain
  "Louvain hierarchical modularity-optimization community detection algorithm
   (Blondel et al. 2008).

   Alternates between:
   1. Local modularity-maximizing node moves
   2. Supernode graph aggregation (preserving internal self-loop weights)"
  (:require [jaal.community.metrics :as metrics]
            [jaal.csr :as csr]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

;; =============================================================================
;; Primitive-Array CSR Fast Path (Zero-Map Hierarchy)
;; =============================================================================

(defn csr-level0-arrays
  "Returns `[n off tgt wts double-self?]` for level 0 of Louvain on a `CSRGraph`.
   Reuses undirected `CSRGraph` arrays with zero repacking when no custom
   `:weight-fn` is supplied (`double-self? = true` so self-loops count as `2*w`)."
  [g weight-fn custom-wf?]
  (let [n (long (:n g))]
    (if (and (csr/undirected? g) (not custom-wf?))
      [n (:out-offsets g) (:out-targets g) (:out-weights g) true]
      (let [bi     (if (csr/undirected? g) g (csr/ensure-bidirectional g))
            undir? (csr/undirected? bi)
            #?(:clj ^ints o-off :cljs o-off) (:out-offsets bi)
            #?(:clj ^ints o-tgt :cljs o-tgt) (:out-targets bi)
            #?(:clj ^doubles o-w :cljs o-w)  (:out-weights bi)
            #?(:clj ^ints i-off :cljs i-off) (:in-offsets bi)
            #?(:clj ^ints i-tgt :cljs i-tgt) (:in-targets bi)
            #?(:clj ^doubles i-w :cljs i-w)  (:in-weights bi)
            unw?   (nil? o-w)
            #?(:clj ^ints s-off :cljs s-off) (csr/make-ints (inc n))
            total
            (if undir?
              (let [tot (alength o-tgt)]
                (loop [i 0]
                  (when (<= i n)
                    (aset s-off i (aget o-off i))
                    (recur (inc i))))
                tot)
              (loop [u 0 acc 0]
                (if (< u n)
                  (let [hi-o (aget o-off (inc u))
                        hi-i (aget i-off (inc u))
                        c    (loop [p (aget o-off u) q (aget i-off u) d 0]
                               (cond
                                 (and (< q hi-i) (= (aget i-tgt q) u)) (recur p (inc q) d)
                                 (and (< p hi-o) (< q hi-i))
                                 (let [vo (aget o-tgt p) vi (aget i-tgt q)]
                                   (cond
                                     (= vo vi) (recur (inc p) (inc q) (inc d))
                                     (< vo vi) (recur (inc p) q (inc d))
                                     :else     (recur p (inc q) (inc d))))
                                 (< p hi-o) (recur (inc p) q (inc d))
                                 (< q hi-i) (recur p (inc q) (inc d))
                                 :else d))]
                    (aset s-off u (int acc))
                    (recur (inc u) (+ acc c)))
                  (do (aset s-off n (int acc)) acc))))
            #?(:clj ^ints s-tgt :cljs s-tgt) (csr/make-ints total)
            #?(:clj ^doubles s-w :cljs s-w)  (csr/make-doubles total)]
        (if undir?
          (loop [u 0]
            (when (< u n)
              (let [hi-o (aget o-off (inc u))]
                (loop [k (aget o-off u)]
                  (when (< k hi-o)
                    (let [v  (aget o-tgt k)
                          rw (if unw? 1 (aget o-w k))
                          wf (double (if custom-wf? (weight-fn rw) (if unw? 1.0 rw)))]
                      (aset s-tgt k v)
                      (aset s-w k (if (= u v) (* 2.0 wf) wf))
                      (recur (inc k))))))
              (recur (inc u))))
          (loop [u 0]
            (when (< u n)
              (let [hi-o (aget o-off (inc u))
                    hi-i (aget i-off (inc u))]
                (loop [p (aget o-off u) q (aget i-off u) out (aget s-off u)]
                  (cond
                    (and (< q hi-i) (= (aget i-tgt q) u)) (recur p (inc q) out)
                    (and (< p hi-o) (< q hi-i))
                    (let [vo (aget o-tgt p) vi (aget i-tgt q)]
                      (cond
                        (= vo vi)
                        (let [rwo (if unw? 1 (aget o-w p))
                              rwi (if unw? 1 (aget i-w q))
                              wo  (double (if custom-wf? (weight-fn rwo) (if unw? 1.0 rwo)))
                              wi  (double (if custom-wf? (weight-fn rwi) (if unw? 1.0 rwi)))]
                          (aset s-tgt out vo)
                          (aset s-w out (+ wo wi))
                          (recur (inc p) (inc q) (inc out)))
                        (< vo vi)
                        (let [rwo (if unw? 1 (aget o-w p))
                              wo  (double (if custom-wf? (weight-fn rwo) (if unw? 1.0 rwo)))]
                          (aset s-tgt out vo)
                          (aset s-w out (if (= u vo) (* 2.0 wo) wo))
                          (recur (inc p) q (inc out)))
                        :else
                        (let [rwi (if unw? 1 (aget i-w q))
                              wi  (double (if custom-wf? (weight-fn rwi) (if unw? 1.0 rwi)))]
                          (aset s-tgt out vi)
                          (aset s-w out wi)
                          (recur p (inc q) (inc out)))))
                    (< p hi-o)
                    (let [vo  (aget o-tgt p)
                          rwo (if unw? 1 (aget o-w p))
                          wo  (double (if custom-wf? (weight-fn rwo) (if unw? 1.0 rwo)))]
                      (aset s-tgt out vo)
                      (aset s-w out (if (= u vo) (* 2.0 wo) wo))
                      (recur (inc p) q (inc out)))
                    (< q hi-i)
                    (let [rwi (if unw? 1 (aget i-w q))
                          wi  (double (if custom-wf? (weight-fn rwi) (if unw? 1.0 rwi)))]
                      (aset s-tgt out (aget i-tgt q))
                      (aset s-w out wi)
                      (recur p (inc q) (inc out))))))
              (recur (inc u)))))
        [n s-off s-tgt s-w false]))))

(defn- shuffle-ints!
  [state #?(:clj ^ints arr :cljs arr) ^long n]
  (loop [i (dec n) st state]
    (if (pos? i)
      (let [[j st'] (rng/next-int st (inc i))
            j       (int j)
            vi      (aget arr i)]
        (aset arr i (aget arr j))
        (aset arr j vi)
        (recur (dec i) st'))
      st)))

(defn- csr-local-move-phase
  "Primitive-array Louvain Phase 1 over CSR arrays `(n, off, tgt, wts)`."
  [n
   #?(:clj ^ints off :cljs off)
   #?(:clj ^ints tgt :cljs tgt)
   #?(:clj ^doubles wts :cljs wts)
   double-self? two-m gamma min-gain max-iters st]
  (let [n         (long n)
        two-m     (double two-m)
        gamma     (double gamma)
        min-gain  (double min-gain)
        max-iters (long max-iters)
        unw?      (nil? wts)
        #?(:clj ^doubles degs :cljs degs)         (csr/make-doubles n)
        #?(:clj ^doubles comm-tot :cljs comm-tot) (csr/make-doubles n)
        #?(:clj ^ints asgn :cljs asgn)            (csr/make-ints n)
        #?(:clj ^ints order :cljs order)          (csr/make-ints n)
        #?(:clj ^ints mark :cljs mark)            (csr/make-ints n)
        #?(:clj ^doubles c-wts :cljs c-wts)       (csr/make-doubles n)
        #?(:clj ^ints touched :cljs touched)      (csr/make-ints n)]
    (loop [u 0]
      (when (< u n)
        (let [lo (aget off u)
              hi (aget off (inc u))
              du (loop [k lo s 0.0]
                   (if (< k hi)
                     (let [v (aget tgt k)
                           w (if unw? 1.0 (aget wts k))]
                       (recur (inc k) (+ s (if (and double-self? (= u v)) (* 2.0 w) w))))
                     s))]
          (aset degs u du)
          (aset comm-tot u du)
          (aset asgn u (int u))
          (aset order u (int u)))
        (recur (inc u))))
    (let [[any-moved st']
          (loop [iter 0 any-mv false s st stamp 1]
            (if (>= iter max-iters)
              [any-mv s]
              (let [s1 (shuffle-ints! s order n)
                    [moved? stamp']
                    (loop [idx 0 mv? false stm stamp]
                      (if (< idx n)
                        (let [u     (aget order idx)
                              ku    (aget degs u)
                              cur-c (aget asgn u)
                              lo    (aget off u)
                              hi    (aget off (inc u))
                              t-cnt (loop [k lo tc 0]
                                      (if (< k hi)
                                        (let [v (aget tgt k)]
                                          (if (= v u)
                                            (recur (inc k) tc)
                                            (let [cv (aget asgn v)
                                                  w  (if unw? 1.0 (aget wts k))]
                                              (if (= (aget mark cv) stm)
                                                (do
                                                  (aset c-wts cv (+ (aget c-wts cv) w))
                                                  (recur (inc k) tc))
                                                (do
                                                  (aset mark cv (int stm))
                                                  (aset c-wts cv w)
                                                  (aset touched tc cv)
                                                  (recur (inc k) (inc tc)))))))
                                        tc))
                              tot-cur-wo (- (aget comm-tot cur-c) ku)
                              k-u-cur    (if (= (aget mark cur-c) stm) (aget c-wts cur-c) 0.0)
                              cur-score  (- k-u-cur (* gamma (/ (* tot-cur-wo ku) two-m)))
                              best-c     (loop [ti 0 bc cur-c bd min-gain]
                                           (if (< ti t-cnt)
                                             (let [cand-c (aget touched ti)]
                                               (if (= cand-c cur-c)
                                                 (recur (inc ti) bc bd)
                                                 (let [tot-cand (aget comm-tot cand-c)
                                                       sc       (- (aget c-wts cand-c)
                                                                   (* gamma (/ (* tot-cand ku) two-m)))
                                                       dq       (/ (* 2.0 (- sc cur-score)) two-m)]
                                                   (if (> dq bd)
                                                     (recur (inc ti) cand-c dq)
                                                     (recur (inc ti) bc bd)))))
                                             bc))]
                          (if (not= best-c cur-c)
                            (do
                              (aset asgn u (int best-c))
                              (aset comm-tot cur-c tot-cur-wo)
                              (aset comm-tot best-c (+ (aget comm-tot best-c) ku))
                              (recur (inc idx) true (inc stm)))
                            (recur (inc idx) mv? (inc stm))))
                        [mv? stm]))]
                (if-not moved?
                  [any-mv s1]
                  (recur (inc iter) true s1 (long stamp'))))))]
      [asgn any-moved st'])))

(defn normalize-int-asgn!
  "Remaps community IDs in `asgn` (`0..n-1`) in-place to contiguous `0..k-1`.
   Returns `k`."
  ^long [^long n #?(:clj ^ints asgn :cljs asgn)]
  (let [#?(:clj ^ints remap :cljs remap) (csr/make-ints n)]
    (loop [i 0]
      (when (< i n)
        (aset remap i (int -1))
        (recur (inc i))))
    (loop [i 0 nxt 0]
      (if (< i n)
        (let [c  (aget asgn i)
              nc (aget remap c)]
          (if (= nc -1)
            (do
              (aset remap c (int nxt))
              (aset asgn i (int nxt))
              (recur (inc i) (inc nxt)))
            (do
              (aset asgn i nc)
              (recur (inc i) nxt))))
        nxt))))

(defn csr-aggregate-level
  "Aggregates CSR `(n, off, tgt, wts)` by `asgn` (`0..k-1`) into supernode CSR
   `[k off' tgt' wts']` in O(V + E) time with zero map allocations."
  [n
   #?(:clj ^ints off :cljs off)
   #?(:clj ^ints tgt :cljs tgt)
   #?(:clj ^doubles wts :cljs wts)
   double-self?
   #?(:clj ^ints asgn :cljs asgn)
   k]
  (let [n    (long n)
        k    (long k)
        unw? (nil? wts)
        #?(:clj ^ints c-cnt :cljs c-cnt)     (csr/make-ints k)
        #?(:clj ^ints c-off :cljs c-off)     (csr/make-ints (inc k))
        #?(:clj ^ints c-cur :cljs c-cur)     (csr/make-ints k)
        #?(:clj ^ints c-nodes :cljs c-nodes) (csr/make-ints n)]
    (loop [u 0]
      (when (< u n)
        (let [c (aget asgn u)]
          (aset c-cnt c (int (inc (aget c-cnt c)))))
        (recur (inc u))))
    (loop [c 0 acc 0]
      (if (< c k)
        (do
          (aset c-off c (int acc))
          (aset c-cur c (int acc))
          (recur (inc c) (+ acc (aget c-cnt c))))
        (aset c-off k (int acc))))
    (loop [u 0]
      (when (< u n)
        (let [c (aget asgn u)
              p (aget c-cur c)]
          (aset c-nodes p (int u))
          (aset c-cur c (int (inc p))))
        (recur (inc u))))
    (let [#?(:clj ^ints mark :cljs mark)       (csr/make-ints k)
          #?(:clj ^doubles acc-w :cljs acc-w)  (csr/make-doubles k)
          #?(:clj ^ints touched :cljs touched) (csr/make-ints k)
          #?(:clj ^ints n-off :cljs n-off)     (csr/make-ints (inc k))
          ;; Pass 1: count distinct supernode edges
          total
          (loop [cu 0 tot 0]
            (if (< cu k)
              (let [stm (inc cu)
                    clo (aget c-off cu)
                    chi (aget c-off (inc cu))
                    deg (loop [ci clo d 0]
                          (if (< ci chi)
                            (let [u  (aget c-nodes ci)
                                  lo (aget off u)
                                  hi (aget off (inc u))
                                  d' (loop [j lo dc d]
                                       (if (< j hi)
                                         (let [cv (aget asgn (aget tgt j))]
                                           (if (not= (aget mark cv) stm)
                                             (do
                                               (aset mark cv (int stm))
                                               (recur (inc j) (inc dc)))
                                             (recur (inc j) dc)))
                                         dc))]
                              (recur (inc ci) (long d')))
                            d))]
                (aset n-off cu (int tot))
                (recur (inc cu) (+ tot deg)))
              (do
                (aset n-off k (int tot))
                tot)))
          #?(:clj ^ints n-tgt :cljs n-tgt)    (csr/make-ints total)
          #?(:clj ^doubles n-w :cljs n-w)     (csr/make-doubles total)]
      ;; Pass 2: accumulate supernode edge weights
      (loop [cu 0]
        (when (< cu k)
          (let [stm (+ k cu 1)
                clo (aget c-off cu)
                chi (aget c-off (inc cu))
                tc  (loop [ci clo t 0]
                      (if (< ci chi)
                        (let [u  (aget c-nodes ci)
                              lo (aget off u)
                              hi (aget off (inc u))
                              t' (loop [j lo tc t]
                                   (if (< j hi)
                                     (let [v  (aget tgt j)
                                           cv (aget asgn v)
                                           w  (if unw? 1.0 (aget wts j))
                                           ew (if (and double-self? (= u v)) (* 2.0 w) w)]
                                       (if (= (aget mark cv) stm)
                                         (do
                                           (aset acc-w cv (+ (aget acc-w cv) ew))
                                           (recur (inc j) tc))
                                         (do
                                           (aset mark cv (int stm))
                                           (aset acc-w cv ew)
                                           (aset touched tc cv)
                                           (recur (inc j) (inc tc)))))
                                     tc))]
                          (recur (inc ci) (long t')))
                        t))
                base (aget n-off cu)]
            (loop [ti 0]
              (when (< ti tc)
                (let [cv (aget touched ti)]
                  (aset n-tgt (+ base ti) cv)
                  (aset n-w (+ base ti) (aget acc-w cv)))
                (recur (inc ti)))))
          (recur (inc cu))))
      [k n-off n-tgt n-w])))

(defn int-asgn->partition
  [^long n ns #?(:clj ^ints asgn :cljs asgn)]
  (metrics/normalize-partition
   (loop [i 0 m (transient {})]
     (if (< i n)
       (recur (inc i) (assoc! m (if (some? ns) (nth ns i) i) (long (aget asgn i))))
       (persistent! m)))))

(defn- csr-detect-hierarchical
  [g opts]
  (let [n0 (long (:n g))]
    (if (zero? n0)
      {:levels [(metrics/normalize-partition {})]}
      (let [gamma      (double (get opts :resolution 1.0))
            min-gain   (double (get opts :min-gain 1e-7))
            max-iters  (long (get opts :max-iterations 100))
            custom-wf? (contains? opts :weight-fn)
            weight-fn  (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
            ns         (:nodes g)
            [_ off0 tgt0 wts0 ds0?] (csr-level0-arrays g weight-fn custom-wf?)
            two-m
            (let [#?(:clj ^ints o0 :cljs o0) off0
                  #?(:clj ^ints t0 :cljs t0) tgt0
                  #?(:clj ^doubles w0 :cljs w0) wts0
                  unw? (nil? w0)]
              (loop [u 0 tm 0.0]
                (if (< u n0)
                  (let [lo (aget o0 u)
                        hi (aget o0 (inc u))
                        du (loop [k lo s 0.0]
                             (if (< k hi)
                               (let [v (aget t0 k)
                                     w (if unw? 1.0 (aget w0 k))]
                                 (recur (inc k) (+ s (if (and ds0? (= u v)) (* 2.0 w) w))))
                               s))]
                    (recur (inc u) (+ tm du)))
                  tm)))]
        (if (<= two-m 0.0)
          (let [#?(:clj ^ints sing :cljs sing) (csr/make-ints n0)]
            (loop [i 0]
              (when (< i n0)
                (aset sing i (int i))
                (recur (inc i))))
            {:levels [(int-asgn->partition n0 ns sing)]})
          (let [#?(:clj ^ints orig-asgn :cljs orig-asgn) (csr/make-ints n0)]
            (loop [i 0]
              (when (< i n0)
                (aset orig-asgn i (int i))
                (recur (inc i))))
            (loop [cur-n   n0
                   cur-off off0
                   cur-tgt tgt0
                   cur-wts wts0
                   ds?     ds0?
                   levels  []
                   st      (init-rng opts)]
              (let [[#?(:clj ^ints lvl-asgn :cljs lvl-asgn) moved? st']
                    (csr-local-move-phase cur-n cur-off cur-tgt cur-wts ds?
                                          two-m gamma min-gain max-iters st)
                    num-c (normalize-int-asgn! cur-n lvl-asgn)]
                ;; Compose orig-asgn in-place
                (loop [i 0]
                  (when (< i n0)
                    (aset orig-asgn i (aget lvl-asgn (aget orig-asgn i)))
                    (recur (inc i))))
                (let [res     (int-asgn->partition n0 ns orig-asgn)
                      levels' (conj levels res)]
                  (if (or (not moved?) (= num-c cur-n))
                    {:levels levels'}
                    (let [[nxt-n nxt-off nxt-tgt nxt-wts]
                          (csr-aggregate-level cur-n cur-off cur-tgt cur-wts ds? lvl-asgn num-c)]
                      (recur (long nxt-n) nxt-off nxt-tgt nxt-wts false levels' st'))))))))))))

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
   (if (csr/csr? g)
     (csr-detect-hierarchical g opts)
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
                   (recur (aggregate-adj cur-adj norm-lvl) new-orig levels' st')))))))))))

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
