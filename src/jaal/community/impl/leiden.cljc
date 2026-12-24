(ns ^:no-doc jaal.community.impl.leiden
  "Leiden community detection algorithm (Traag, Waltman & van Eck 2019).

   Improves on Louvain with a refinement phase between local moving and graph
   aggregation, guaranteeing that every detected community is internally
   connected."
  (:require [jaal.community.impl.louvain :as louvain]
            [jaal.community.metrics :as metrics]
            [jaal.csr :as csr]
            [jaal.internal.queue :as q]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/from-opts opts))

;; =============================================================================
;; Primitive-Array CSR Fast Path (Leiden)
;; =============================================================================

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

(defn- csr-compute-degs
  [n
   #?(:clj ^ints off :cljs off)
   #?(:clj ^ints tgt :cljs tgt)
   #?(:clj ^doubles wts :cljs wts)
   double-self?]
  (let [n    (long n)
        unw? (nil? wts)
        #?(:clj ^doubles degs :cljs degs) (csr/make-doubles n)]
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
          (aset degs u du))
        (recur (inc u))))
    degs))

(defn- csr-fast-local-move
  "Primitive-array queue-driven Leiden Phase 1 over CSR arrays."
  [n
   #?(:clj ^ints off :cljs off)
   #?(:clj ^ints tgt :cljs tgt)
   #?(:clj ^doubles wts :cljs wts)
   #?(:clj ^doubles degs :cljs degs)
   two-m gamma min-gain
   #?(:clj ^ints init-asgn :cljs init-asgn)
   st]
  (let [n        (long n)
        two-m    (double two-m)
        gamma    (double gamma)
        min-gain (double min-gain)
        unw?     (nil? wts)
        cap      (inc n)
        #?(:clj ^ints asgn :cljs asgn)            (csr/make-ints n)
        #?(:clj ^doubles comm-tot :cljs comm-tot) (csr/make-doubles n)
        #?(:clj ^ints order :cljs order)          (csr/make-ints n)
        #?(:clj ^ints q-arr :cljs q-arr)          (csr/make-ints cap)
        #?(:clj ^bytes in-q :cljs in-q)           (csr/make-bytes n)
        #?(:clj ^ints mark :cljs mark)            (csr/make-ints n)
        #?(:clj ^doubles c-wts :cljs c-wts)       (csr/make-doubles n)
        #?(:clj ^ints touched :cljs touched)      (csr/make-ints n)]
    (loop [i 0]
      (when (< i n)
        (let [c (aget init-asgn i)]
          (aset asgn i c)
          (aset comm-tot c (+ (aget comm-tot c) (aget degs i)))
          (aset order i (int i)))
        (recur (inc i))))
    (let [st1 (shuffle-ints! st order n)]
      (loop [i 0]
        (when (< i n)
          (let [u (aget order i)]
            (aset q-arr i u)
            (aset in-q u (byte 1)))
          (recur (inc i))))
      (loop [qh 0 qt n stm 1]
        (when (not= qh qt)
          (let [u     (aget q-arr qh)
                qh'   (let [nh (inc qh)] (if (= nh cap) 0 nh))
                _     (aset in-q u (byte 0))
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
                (let [qt' (loop [k lo t qt]
                            (if (< k hi)
                              (let [v (aget tgt k)]
                                (if (and (not= v u)
                                         (not= (aget asgn v) best-c)
                                         (zero? (aget in-q v)))
                                  (do
                                    (aset in-q v (byte 1))
                                    (aset q-arr t v)
                                    (let [nt (inc t)]
                                      (recur (inc k) (if (= nt cap) 0 nt))))
                                  (recur (inc k) t)))
                              t))]
                  (recur qh' (long qt') (inc stm))))
              (recur qh' qt (inc stm))))))
      [asgn st1])))

(defn- csr-refine-partition
  "Primitive-array Leiden Phase 2 refinement over CSR arrays."
  [n
   #?(:clj ^ints off :cljs off)
   #?(:clj ^ints tgt :cljs tgt)
   #?(:clj ^doubles wts :cljs wts)
   #?(:clj ^doubles degs :cljs degs)
   two-m gamma
   #?(:clj ^ints coarse :cljs coarse)
   num-coarse st]
  (let [n          (long n)
        two-m      (double two-m)
        gamma      (double gamma)
        num-coarse (long num-coarse)
        unw?       (nil? wts)
        #?(:clj ^ints g-cnt :cljs g-cnt)       (csr/make-ints num-coarse)
        #?(:clj ^ints g-off :cljs g-off)       (csr/make-ints (inc num-coarse))
        #?(:clj ^ints g-cur :cljs g-cur)       (csr/make-ints num-coarse)
        #?(:clj ^ints g-nodes :cljs g-nodes)   (csr/make-ints n)
        #?(:clj ^ints ref-asgn :cljs ref-asgn) (csr/make-ints n)
        #?(:clj ^doubles ref-vol :cljs ref-vol) (csr/make-doubles n)
        #?(:clj ^ints ref-cnt :cljs ref-cnt)   (csr/make-ints n)
        #?(:clj ^ints sub-buf :cljs sub-buf)   (csr/make-ints n)
        #?(:clj ^ints mark :cljs mark)         (csr/make-ints n)
        #?(:clj ^doubles c-wts :cljs c-wts)    (csr/make-doubles n)
        #?(:clj ^ints touched :cljs touched)   (csr/make-ints n)]
    (loop [u 0]
      (when (< u n)
        (let [c (aget coarse u)]
          (aset g-cnt c (int (inc (aget g-cnt c)))))
        (recur (inc u))))
    (loop [c 0 acc 0]
      (if (< c num-coarse)
        (do
          (aset g-off c (int acc))
          (aset g-cur c (int acc))
          (recur (inc c) (+ acc (aget g-cnt c))))
        (aset g-off num-coarse (int acc))))
    (loop [u 0]
      (when (< u n)
        (let [c (aget coarse u)
              p (aget g-cur c)]
          (aset g-nodes p (int u))
          (aset g-cur c (int (inc p))))
        (recur (inc u))))
    (let [[_ st']
          (loop [cid 0 next-cid 0 s st stm 1]
            (if (< cid num-coarse)
              (let [glo (aget g-off cid)
                    ghi (aget g-off (inc cid))
                    sz  (- ghi glo)
                    vol-s
                    (loop [i 0 vs 0.0]
                      (if (< i sz)
                        (let [u (aget g-nodes (+ glo i))]
                          (aset sub-buf i u)
                          (recur (inc i) (+ vs (aget degs u))))
                        vs))
                    s1 (shuffle-ints! s sub-buf sz)]
                ;; Initialize singleton refined communities for subset
                (loop [i 0]
                  (when (< i sz)
                    (let [u  (aget sub-buf i)
                          rc (+ next-cid i)]
                      (aset ref-asgn u (int rc))
                      (aset ref-vol rc (aget degs u))
                      (aset ref-cnt rc (int 1)))
                    (recur (inc i))))
                (let [stm'
                      (loop [i 0 stmp stm]
                        (if (< i sz)
                          (let [u  (aget sub-buf i)
                                cu (aget ref-asgn u)]
                            (if (= 1 (aget ref-cnt cu))
                              (let [ku (aget degs u)
                                    lo (aget off u)
                                    hi (aget off (inc u))
                                    ;; Compute weight from u into S and into each refined community T in S
                                    [w-in-s t-cnt]
                                    (loop [k lo ws 0.0 tc 0]
                                      (if (< k hi)
                                        (let [v (aget tgt k)]
                                          (if (and (not= v u) (= (aget coarse v) cid))
                                            (let [w  (if unw? 1.0 (aget wts k))
                                                  rv (aget ref-asgn v)]
                                              (if (= (aget mark rv) stmp)
                                                (do
                                                  (aset c-wts rv (+ (aget c-wts rv) w))
                                                  (recur (inc k) (+ ws w) tc))
                                                (do
                                                  (aset mark rv (int stmp))
                                                  (aset c-wts rv w)
                                                  (aset touched tc rv)
                                                  (recur (inc k) (+ ws w) (inc tc)))))
                                            (recur (inc k) ws tc)))
                                        [ws tc]))]
                                (when (>= w-in-s (* gamma (/ (* ku (- vol-s ku)) two-m)))
                                  (let [best-c
                                        (loop [ti 0 bc cu bd 0.0]
                                          (if (< ti t-cnt)
                                            (let [tc-id (aget touched ti)]
                                              (if (= tc-id cu)
                                                (recur (inc ti) bc bd)
                                                (let [vt   (aget ref-vol tc-id)
                                                      gain (- (aget c-wts tc-id)
                                                              (* gamma (/ (* ku vt) two-m)))]
                                                  (if (> gain bd)
                                                    (recur (inc ti) tc-id gain)
                                                    (recur (inc ti) bc bd)))))
                                            bc))]
                                    (when (not= best-c cu)
                                      (aset ref-asgn u (int best-c))
                                      (aset ref-vol cu 0.0)
                                      (aset ref-cnt cu (int 0))
                                      (aset ref-vol best-c (+ (aget ref-vol best-c) ku))
                                      (aset ref-cnt best-c (int (inc (aget ref-cnt best-c)))))))
                                (recur (inc i) (inc stmp)))
                              (recur (inc i) stmp)))
                          stmp))]
                  (recur (inc cid) (+ next-cid sz) s1 (long stm'))))
              [next-cid s]))]
      [ref-asgn st'])))

(defn- csr-split-disconnected
  "Splits any community whose induced subgraph in level-0 CSR `(off0, tgt0)`
   is disconnected, returning a fresh `int[]` of connected community IDs."
  [^long n0
   #?(:clj ^ints off0 :cljs off0)
   #?(:clj ^ints tgt0 :cljs tgt0)
   #?(:clj ^ints asgn :cljs asgn)]
  (let [#?(:clj ^bytes vis :cljs vis)     (csr/make-bytes n0)
        #?(:clj ^ints q-arr :cljs q-arr)  (csr/make-ints n0)
        #?(:clj ^ints out :cljs out)      (csr/make-ints n0)]
    (loop [start 0 nid 0]
      (when (< start n0)
        (if (not= (aget vis start) 0)
          (recur (inc start) nid)
          (let [cid (aget asgn start)]
            (aset vis start (byte 1))
            (aset q-arr 0 (int start))
            (aset out start (int nid))
            (loop [qh 0 qt 1]
              (when (< qh qt)
                (let [u   (aget q-arr qh)
                      lo  (aget off0 u)
                      hi  (aget off0 (inc u))
                      qt' (loop [k lo t qt]
                            (if (< k hi)
                              (let [v (aget tgt0 k)]
                                (if (and (zero? (aget vis v)) (= (aget asgn v) cid))
                                  (do
                                    (aset vis v (byte 1))
                                    (aset out v (int nid))
                                    (aset q-arr t v)
                                    (recur (inc k) (inc t)))
                                  (recur (inc k) t)))
                              t))]
                  (recur (inc qh) (long qt')))))
            (recur (inc start) (inc nid))))))
    out))

(defn- csr-detect-hierarchical
  [g opts]
  (let [n0 (long (:n g))]
    (if (zero? n0)
      {:levels [(metrics/normalize-partition {})]}
      (let [gamma      (double (get opts :resolution 1.0))
            min-gain   (double (get opts :min-gain 1e-7))
            max-levels (long (get opts :max-levels 50))
            custom-wf? (contains? opts :weight-fn)
            weight-fn  (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
            ns         (:nodes g)
            [_ off0 tgt0 wts0 ds0?] (louvain/csr-level0-arrays g weight-fn custom-wf?)
            #?(:clj ^doubles degs0 :cljs degs0) (csr-compute-degs n0 off0 tgt0 wts0 ds0?)
            two-m      (loop [i 0 s 0.0]
                         (if (< i n0)
                           (recur (inc i) (+ s (aget degs0 i)))
                           s))]
        (if (<= two-m 0.0)
          (let [#?(:clj ^ints sing :cljs sing) (csr/make-ints n0)]
            (loop [i 0]
              (when (< i n0)
                (aset sing i (int i))
                (recur (inc i))))
            {:levels [(louvain/int-asgn->partition n0 ns sing)]})
          (let [#?(:clj ^ints init0 :cljs init0)     (csr/make-ints n0)
                #?(:clj ^ints orig-asgn :cljs orig-asgn) (csr/make-ints n0)
                #?(:clj ^ints tmp-orig :cljs tmp-orig)   (csr/make-ints n0)]
            (loop [i 0]
              (when (< i n0)
                (aset init0 i (int i))
                (aset orig-asgn i (int i))
                (recur (inc i))))
            (loop [lvl      0
                   cur-n    n0
                   cur-off  off0
                   cur-tgt  tgt0
                   cur-wts  wts0
                   ds?      ds0?
                   cur-init init0
                   levels   []
                   st       (init-rng opts)]
              (let [degs (if (zero? lvl) degs0 (csr-compute-degs cur-n cur-off cur-tgt cur-wts ds?))
                    [#?(:clj ^ints coarse :cljs coarse) st1]
                    (csr-fast-local-move cur-n cur-off cur-tgt cur-wts degs
                                         two-m gamma min-gain cur-init st)
                    num-coarse (louvain/normalize-int-asgn! cur-n coarse)]
                (loop [i 0]
                  (when (< i n0)
                    (aset tmp-orig i (aget coarse (aget orig-asgn i)))
                    (recur (inc i))))
                (let [orig-conn (csr-split-disconnected n0 off0 tgt0 tmp-orig)
                      res       (louvain/int-asgn->partition n0 ns orig-conn)
                      levels'   (conj levels res)]
                  (if (or (>= lvl max-levels) (= num-coarse cur-n))
                    {:levels levels'}
                    (let [[#?(:clj ^ints ref-raw :cljs ref-raw) st2]
                          (csr-refine-partition cur-n cur-off cur-tgt cur-wts degs
                                                two-m gamma coarse num-coarse st1)
                          num-ref (louvain/normalize-int-asgn! cur-n ref-raw)]
                      (if (= num-ref cur-n)
                        {:levels levels'}
                        (let [[nxt-n nxt-off nxt-tgt nxt-wts]
                              (louvain/csr-aggregate-level cur-n cur-off cur-tgt cur-wts ds? ref-raw num-ref)
                              #?(:clj ^ints nxt-init :cljs nxt-init) (csr/make-ints num-ref)]
                          (loop [u 0]
                            (when (< u cur-n)
                              (aset nxt-init (aget ref-raw u) (aget coarse u))
                              (recur (inc u))))
                          (loop [i 0]
                            (when (< i n0)
                              (aset orig-asgn i (aget ref-raw (aget orig-asgn i)))
                              (recur (inc i))))
                          (recur (inc lvl) (long nxt-n) nxt-off nxt-tgt nxt-wts
                                 false nxt-init levels' st2))))))))))))))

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
                               (fn [[_bc bd :as best] cand-c k-u-cand]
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
            (>= w-in-s (* gamma (/ (* ku (- vol-s ku)) two-m)))))
        [ref-asgn _ _]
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
                     (reduce-kv (fn [[_bc bd :as best] tc w-u-t]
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
    [ref-asgn (+ start-cid (count order)) st1]))

(defn- refine-partition
  [adj degs two-m gamma coarse-asgn st]
  (let [groups (reduce-kv (fn [m u c] (update m c (fnil conj []) u)) {} coarse-asgn)
        [ref-asgn _ st'] (reduce (fn [[ref-acc next-cid s] subset]
                                   (let [[sub-ref next-cid' s'] (refine-subset adj degs two-m gamma subset next-cid s)]
                                     [(merge ref-acc sub-ref) next-cid' s']))
                                 [{} 0 st]
                                 (vals groups))]
    [ref-asgn st']))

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

(defn- validate-opts!
  [opts]
  (let [mg (get opts :min-gain 1e-7)]
    (when-not (and (number? mg) (pos? mg))
      (throw (ex-info (str ":min-gain must be a positive number, got: " (pr-str mg))
                      {:min-gain mg})))))

(defn detect-hierarchical
  "Runs full hierarchical Leiden community detection, returning
   `{:levels [level-0-result ... final-result]}` where every community at every
   level is guaranteed internally connected."
  ([g] (detect-hierarchical g {}))
  ([g opts]
   (validate-opts! opts)
   (if (csr/csr? g)
     (csr-detect-hierarchical g opts)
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
                   (let [[ref-raw st2] (refine-partition cur-adj degs two-m gamma coarse-norm st1)
                         ref-norm  (:assignments (metrics/normalize-partition ref-raw))
                         num-ref   (count (set (vals ref-norm)))]
                     (if (= num-ref (count cur-adj))
                       {:levels levels'}
                       ;; Next level's nodes are refined communities, initialized with their coarse community!
                       (let [next-adj  (aggregate-adj cur-adj ref-norm)
                             next-init (reduce-kv (fn [m u rc] (assoc m rc (get coarse-norm u))) {} ref-norm)
                             next-orig (compose-assignments orig-asgn ref-norm)]
                         (recur (inc lvl) next-adj next-init next-orig levels' st2))))))))))))))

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
