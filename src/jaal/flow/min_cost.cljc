(ns jaal.flow.min-cost
  "Minimum-Cost Flow algorithms for directed capacitated networks with node
   supplies/demands (`demand < 0` = supply, `demand > 0` = demand):
   - `successive-shortest-path`: Johnson potentials + Dijkstra augmenting paths
   - `network-simplex`: Primal Spanning-Tree Network Simplex"
  (:require [clojure.math :as math]
            [jaal.csr :as csr]
            [jaal.internal.pairing-heap :as pq]
            [jaal.model :as model]))

;; =============================================================================
;; Shared Extraction & Validation
;; =============================================================================

(defn- default-demand
  [node-data]
  (cond
    (number? node-data) node-data
    (map? node-data)    (get node-data :demand 0)
    :else               0))

(defn- ensure-directed!
  [g fn-name]
  (when-not (if (csr/csr? g) (csr/directed? g) (model/directed? g))
    (throw (ex-info (str fn-name " expects a directed graph")
                    {:kind (:kind g)}))))

(defn- extract-problem
  [g demand-fn capacity-fn cost-fn]
  (if (csr/csr? g)
    (let [n  (long (:n g))
          ns (:nodes g)
          #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
          #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
          #?(:clj ^doubles out-w :cljs out-w)  (:out-weights g)
          demands (loop [i 0 m (transient {})]
                    (if (< i n)
                      (let [u (if (some? ns) (nth ns i) i)]
                        (recur (inc i) (assoc! m u (demand-fn u))))
                      (persistent! m)))
          bal     (reduce + 0 (vals demands))
          supply  (reduce (fn [s d] (if (neg? d) (+ s (- d)) s)) 0 (vals demands))
          arcs    (loop [u 0 acc (transient [])]
                    (if (< u n)
                      (let [u-id (if (some? ns) (nth ns u) u)
                            lo   (aget out-off u)
                            hi   (aget out-off (inc u))
                            acc' (loop [k lo a acc]
                                   (if (< k hi)
                                     (let [v (aget out-tgt k)]
                                       (if (= u v)
                                         (recur (inc k) a)
                                         (let [w   (if (some? out-w) (aget out-w k) 1)
                                               cap (capacity-fn w)]
                                           (if (pos? cap)
                                             (let [v-id (if (some? ns) (nth ns v) v)]
                                               (recur (inc k)
                                                      (conj! a {:from u-id :to v-id :cap cap :cost (cost-fn w)})))
                                             (recur (inc k) a)))))
                                     a))]
                        (recur (inc u) acc'))
                      (persistent! acc)))]
      {:demands demands
       :balance bal
       :supply  supply
       :arcs    arcs})
    (let [demands (reduce-kv (fn [m u data]
                               (assoc m u (demand-fn data)))
                             {}
                             (:nodes g))
          bal     (reduce + 0 (vals demands))
          supply  (reduce (fn [s d] (if (neg? d) (+ s (- d)) s)) 0 (vals demands))
          arcs    (vec (for [[u nbrs] (:out-edges g)
                             [v data] nbrs
                             :when    (not= u v)
                             :let     [cap (capacity-fn data)]
                             :when    (pos? cap)]
                         {:from u :to v :cap cap :cost (cost-fn data)}))]
      {:demands demands
       :balance bal
       :supply  supply
       :arcs    arcs})))

;; =============================================================================
;; Successive Shortest Path (Potentials + Dijkstra)
;; =============================================================================

(defn- build-ssp-network
  "Builds indexed residual arc vector (forward = 2*i, reverse = 2*i + 1) and
   adjacency index `{u [arc-idx ...]}` including super-source and super-sink."
  [demands orig-arcs]
  (let [add-pair (fn [[arcs adj] u v cap cost orig?]
                   (let [fwd-idx (count arcs)
                         rev-idx (inc fwd-idx)]
                     [(-> arcs
                          (conj {:from u :to v :cap cap :rem cap :cost cost :rev rev-idx :orig? orig?})
                          (conj {:from v :to u :cap 0   :rem 0   :cost (- cost) :rev fwd-idx :orig? false}))
                      (-> adj
                          (update u (fnil conj []) fwd-idx)
                          (update v (fnil conj []) rev-idx))]))
        state0   (reduce (fn [st {:keys [from to cap cost]}]
                           (add-pair st from to cap cost true))
                         [[] {}]
                         orig-arcs)]
    (reduce-kv (fn [st u d]
                 (cond
                   (neg? d) (add-pair st ::src u (- d) 0 false)
                   (pos? d) (add-pair st u ::snk d 0 false)
                   :else    st))
               state0
               demands)))

(defn- init-potentials-bf
  "Computes initial vertex potentials via Bellman-Ford (initialized to 0 at all
   vertices, as in Johnson's algorithm) when negative-cost arcs exist.
   Returns `{node pi}`, or `:negative-cycle`."
  [arcs nodes]
  (let [n (count nodes)]
    (loop [i  0
           pi (zipmap nodes (repeat 0))]
      (let [[pi' changed?]
            (reduce (fn [[p ch?] {:keys [from to rem cost]}]
                      (if (pos? rem)
                        (let [cand (+ (get p from 0) cost)
                              cur  (get p to 0)]
                          (if (< cand cur)
                            [(assoc p to cand) true]
                            [p ch?]))
                        [p ch?]))
                    [pi false]
                    arcs)]
        (cond
          (not changed?) pi'
          (>= i n)       :negative-cycle
          :else          (recur (inc i) pi'))))))

(defn- ssp-dijkstra
  "Runs Dijkstra with reduced costs `cost + pi[u] - pi[v]` from `::src`."
  [arcs adj pi]
  (let [pq-cmp (fn [[d1 _] [d2 _]] (<= (compare d1 d2) 0))]
    (loop [frontier (pq/push (pq/heap pq-cmp) [0 ::src])
           dists    {::src 0}
           prev-arc {}
           settled  #{}]
      (if-let [[[du u] rest-pq] (pq/pop frontier)]
        (if (contains? settled u)
          (recur rest-pq dists prev-arc settled)
          (let [settled' (conj settled u)
                pi-u     (get pi u 0)
                [pq' ds' pa']
                (reduce (fn [[q-acc ds pa] arc-idx]
                          (let [{:keys [to rem cost]} (nth arcs arc-idx)]
                            (if (or (<= rem 0) (contains? settled' to))
                              [q-acc ds pa]
                              (let [rc   (+ cost pi-u (- (get pi to 0)))
                                    cand (+ du rc)
                                    prev (get ds to)]
                                (if (or (nil? prev) (< cand prev))
                                  [(pq/push q-acc [cand to])
                                   (assoc ds to cand)
                                   (assoc pa to arc-idx)]
                                  [q-acc ds pa])))))
                        [rest-pq dists prev-arc]
                        (get adj u))]
            (recur pq' ds' pa' settled')))
        {:dists dists :prev-arc prev-arc}))))

(defn successive-shortest-path
  "Solves the Minimum-Cost Flow problem on directed graph `g` using Successive
   Shortest Path with Johnson vertex potentials and Dijkstra.

   - 1-arity: reads node demands (`number` or `:demand` key) and edge
     `{:capacity c :cost k}` maps.
   - 4-arity: uses `(demand-fn node-data)`, `(capacity-fn edge-data)`, and
     `(cost-fn edge-data)`.

   Demand convention: negative = supply, positive = demand.
   Returns `{:cost total-cost, :flows {[u v] flow ...}}`, `nil` if unbalanced
   or infeasible, or `:negative-cycle` if a negative-cost cycle exists."
  ([g]
   (successive-shortest-path g default-demand :capacity :cost))
  ([g demand-fn capacity-fn cost-fn]
   (ensure-directed! g "successive-shortest-path")
   (let [{:keys [demands balance supply arcs]} (extract-problem g demand-fn capacity-fn cost-fn)]
     (when (zero? balance)
       (if (and (zero? supply) (not-any? #(neg? (:cost %)) arcs))
         {:cost 0 :flows {}}
         (let [[net-arcs adj] (build-ssp-network demands arcs)
               has-neg?       (boolean (some #(neg? (:cost %)) arcs))
               all-nodes      (into [::src ::snk] (keys demands))
               init-pi        (if has-neg?
                                (init-potentials-bf net-arcs all-nodes)
                                {})]
           (if (= :negative-cycle init-pi)
             :negative-cycle
             (loop [cur-arcs net-arcs
                    pi       init-pi
                    pushed   0]
               (if (>= pushed supply)
                 (let [flows (reduce (fn [m {:keys [from to cap rem orig?]}]
                                       (if (and orig? (< rem cap))
                                         (assoc m [from to] (- cap rem))
                                         m))
                                     {}
                                     cur-arcs)
                       cost  (reduce (fn [c {:keys [cap rem cost orig?]}]
                                       (if (and orig? (< rem cap))
                                         (+ c (* (- cap rem) cost))
                                         c))
                                     0
                                     cur-arcs)]
                   {:cost cost :flows flows})
                 (let [{:keys [dists prev-arc]} (ssp-dijkstra cur-arcs adj pi)]
                   (when (contains? dists ::snk)
                     (let [pi' (reduce-kv (fn [p u du]
                                            (assoc p u (+ (get p u 0) du)))
                                          pi
                                          dists)
                           ;; Trace path from ::snk back to ::src for bottleneck
                           path-idxs (loop [v   ::snk
                                            acc ()]
                                       (if (= v ::src)
                                         acc
                                         (let [ai (get prev-arc v)]
                                           (recur (:from (nth cur-arcs ai)) (conj acc ai)))))
                           bn        (reduce (fn [b ai]
                                               (min b (:rem (nth cur-arcs ai))))
                                             (- supply pushed)
                                             path-idxs)
                           arcs'     (reduce (fn [as ai]
                                               (let [ri (:rev (nth as ai))]
                                                 (-> as
                                                     (update-in [ai :rem] - bn)
                                                     (update-in [ri :rem] + bn))))
                                             cur-arcs
                                             path-idxs)]
                       (recur arcs' pi' (+ pushed bn))))))))))))))

;; =============================================================================
;; Primal Network Simplex (Block-Search Pricing + Incremental Tree Updates)
;; =============================================================================

(defn- make-objs
  [n]
  #?(:clj  (object-array n)
     :cljs (make-array n)))

(defn network-simplex
  "Solves the Minimum-Cost Flow problem on directed graph `g` using Primal
   Spanning-Tree Network Simplex with block-search pricing, Cunningham's
   strongly-feasible leaving rule, and incremental Barr-Glover-Klingman
   spanning-tree and potential updates.

   - 1-arity: reads node demands (`number` or `:demand` key) and edge
     `{:capacity c :cost k}` maps.
   - 4-arity: uses `(demand-fn node-data)`, `(capacity-fn edge-data)`, and
     `(cost-fn edge-data)`.

   Demand convention: negative = supply, positive = demand.
   Returns `{:cost total-cost, :flows {[u v] flow ...}}`, or `nil` if
   unbalanced or infeasible."
  ([g]
   (network-simplex g default-demand :capacity :cost))
  ([g demand-fn capacity-fn cost-fn]
   (ensure-directed! g "network-simplex")
   (let [{:keys [demands balance supply arcs]} (extract-problem g demand-fn capacity-fn cost-fn)]
     (when (zero? balance)
       (if (and (zero? supply) (not-any? #(neg? (:cost %)) arcs))
         {:cost 0 :flows {}}
         (let [nodes      (vec (keys demands))
               n          (count nodes)
               root       n
               num-nodes  (inc n)
               node->idx  (loop [i 0 m (transient {})]
                            (if (< i n)
                              (recur (inc i) (assoc! m (nth nodes i) i))
                              (persistent! m)))
               orig-cnt   (count arcs)
               total-arcs (+ orig-cnt n)
               max-cost   (reduce (fn [s a] (+ s (abs (:cost a)))) 1 arcs)
               big-m      (* num-nodes max-cost)
               big-cap    (+ supply (reduce + 1 (map :cap arcs)))
               ;; Arc arrays (0..orig-cnt-1 real, orig-cnt..total-arcs-1 artificial)
               ;; state: +1 = LOWER (at 0), 0 = TREE, -1 = UPPER (at cap)
               #?(:clj ^ints a-src :cljs a-src)       (csr/make-ints total-arcs)
               #?(:clj ^ints a-dst :cljs a-dst)       (csr/make-ints total-arcs)
               #?(:clj ^ints a-state :cljs a-state)   (csr/make-ints total-arcs)
               #?(:clj ^objects a-cap :cljs a-cap)    (make-objs total-arcs)
               #?(:clj ^objects a-cost :cljs a-cost)  (make-objs total-arcs)
               #?(:clj ^objects a-flow :cljs a-flow)  (make-objs total-arcs)
               ;; Spanning-tree arrays (0..n-1 real vertices, n = root)
               #?(:clj ^ints parent :cljs parent)         (csr/make-ints num-nodes)
               #?(:clj ^ints pred-arc :cljs pred-arc)     (csr/make-ints num-nodes)
               #?(:clj ^ints pred-dir :cljs pred-dir)     (csr/make-ints num-nodes)
               #?(:clj ^ints thread :cljs thread)         (csr/make-ints num-nodes)
               #?(:clj ^ints rev-thread :cljs rev-thread) (csr/make-ints num-nodes)
               #?(:clj ^ints succ-num :cljs succ-num)     (csr/make-ints num-nodes)
               #?(:clj ^ints last-succ :cljs last-succ)   (csr/make-ints num-nodes)
               #?(:clj ^objects pi :cljs pi)              (make-objs num-nodes)
               ;; Temporary stem buffers for tree re-rooting
               #?(:clj ^ints stem-nodes :cljs stem-nodes) (csr/make-ints num-nodes)
               #?(:clj ^ints stem-old-sz :cljs stem-old-sz) (csr/make-ints num-nodes)
               #?(:clj ^ints stem-orig-last :cljs stem-orig-last) (csr/make-ints num-nodes)
               #?(:clj ^ints stem-orig-rev :cljs stem-orig-rev) (csr/make-ints num-nodes)
               #?(:clj ^ints stem-orig-after :cljs stem-orig-after) (csr/make-ints num-nodes)
               #?(:clj ^ints stem-par-arc :cljs stem-par-arc) (csr/make-ints num-nodes)
               #?(:clj ^ints stem-par-dir :cljs stem-par-dir) (csr/make-ints num-nodes)
               block-size (long (max 16 (min total-arcs (long (math/sqrt (* 2.0 (double total-arcs)))))))]
           ;; Populate original arcs
           (loop [i 0]
             (when (< i orig-cnt)
               (let [{:keys [from to cap cost]} (nth arcs i)]
                 (aset a-src i (int (get node->idx from)))
                 (aset a-dst i (int (get node->idx to)))
                 (aset a-state i (int 1))
                 (aset a-cap i cap)
                 (aset a-cost i cost)
                 (aset a-flow i 0))
               (recur (inc i))))
           ;; Initialize root & artificial star tree (upward-strongly-feasible)
           (aset parent root (int -1))
           (aset pred-arc root (int -1))
           (aset pred-dir root (int 0))
           (aset thread root (int 0))
           (aset rev-thread root (int (dec n)))
           (aset succ-num root (int num-nodes))
           (aset last-succ root (int (dec n)))
           (aset pi root 0)
           (loop [u 0]
             (when (< u n)
               (let [d   (get demands (nth nodes u) 0)
                     idx (+ orig-cnt u)]
                 (if (<= d 0)
                   (do
                     (aset a-src idx (int u))
                     (aset a-dst idx (int root))
                     (aset a-flow idx (- d))
                     (aset pred-dir u (int 1))
                     (aset pi u (- big-m)))
                   (do
                     (aset a-src idx (int root))
                     (aset a-dst idx (int u))
                     (aset a-flow idx d)
                     (aset pred-dir u (int -1))
                     (aset pi u big-m)))
                 (aset a-state idx (int 0))
                 (aset a-cap idx big-cap)
                 (aset a-cost idx big-m)
                 (aset parent u (int root))
                 (aset pred-arc u (int idx))
                 (aset thread u (int (if (= u (dec n)) root (inc u))))
                 (aset rev-thread u (int (if (zero? u) root (dec u))))
                 (aset succ-num u (int 1))
                 (aset last-succ u (int u)))
               (recur (inc u))))
           ;; Helper: block-search pricing returning [enter-idx next-cursor] or nil
           (letfn [(find-entering [start-arc]
                     (loop [scanned 0
                            cur     (long start-arc)
                            in-blk  0
                            best-e  -1
                            best-v  0]
                       (if (>= scanned total-arcs)
                         (when (not= best-e -1) [best-e cur])
                         (let [st  (aget a-state cur)
                               nxt (let [nx (inc cur)] (if (== nx total-arcs) 0 nx))
                               [be bv]
                               (if (zero? st)
                                 [best-e best-v]
                                 (let [rc  (+ (aget a-cost cur)
                                              (- (aget pi (aget a-src cur))
                                                 (aget pi (aget a-dst cur))))
                                       val (if (== st 1) rc (- rc))]
                                   (if (< val best-v)
                                     [cur val]
                                     [best-e best-v])))
                               ib' (inc in-blk)]
                           (if (and (>= ib' block-size) (not= be -1))
                             [be nxt]
                             (recur (inc scanned) nxt (if (>= ib' block-size) 0 ib') be bv))))))
                   (find-join [u v]
                     (loop [a (long u) b (long v)]
                       (if (== a b)
                         a
                         (if (< (aget succ-num a) (aget succ-num b))
                           (recur (aget parent a) b)
                           (recur a (aget parent b))))))
                   (pivot-tree! [u-in v-in in-arc u-out]
                     ;; 1. Detach T2 (rooted at u-out) from main tree T1
                     (let [v-out        (aget parent u-out)
                           old-succ-num (aget succ-num u-out)
                           old-last     (aget last-succ u-out)
                           before-t2    (aget rev-thread u-out)
                           after-t2     (aget thread old-last)]
                       (aset thread before-t2 after-t2)
                       (aset rev-thread after-t2 before-t2)
                       (loop [p v-out]
                         (when (not= p -1)
                           (aset succ-num p (int (- (aget succ-num p) old-succ-num)))
                           (when (== (aget last-succ p) old-last)
                             (aset last-succ p before-t2))
                           (recur (aget parent p))))
                       ;; 2. Re-root T2 at u-in (when u-in != u-out)
                       (let [new-last
                             (if (== u-in u-out)
                               old-last
                               (let [k          (loop [cur u-in idx 0]
                                                  (aset stem-nodes idx (int cur))
                                                  (aset stem-old-sz idx (aget succ-num cur))
                                                  (aset stem-orig-last idx (aget last-succ cur))
                                                  (aset stem-orig-rev idx (aget rev-thread cur))
                                                  (aset stem-orig-after idx (aget thread (aget last-succ cur)))
                                                  (aset stem-par-arc idx (aget pred-arc cur))
                                                  (aset stem-par-dir idx (aget pred-dir cur))
                                                  (if (== cur u-out)
                                                    idx
                                                    (recur (aget parent cur) (inc idx))))
                                     ;; Splice each s_{i-1} out of s_i's thread and link s_0 -> s_1 -> ... -> s_k
                                     final-last (loop [i 1 tail (aget stem-orig-last 0)]
                                                  (if (> i k)
                                                    tail
                                                    (let [prev-last (aget stem-orig-last (dec i))
                                                          prev-rev  (aget stem-orig-rev (dec i))
                                                          si        (aget stem-nodes i)
                                                          si-last   (aget stem-orig-last i)
                                                          si-last'  (if (== si-last prev-last) prev-rev si-last)]
                                                      ;; Splice [prev-s .. prev-last] out of si's block
                                                      (when (not= si-last prev-last)
                                                        (let [after-prev (aget stem-orig-after (dec i))]
                                                          (aset thread prev-rev after-prev)
                                                          (aset rev-thread after-prev prev-rev)))
                                                      ;; Append [si .. si-last'] after tail
                                                      (aset thread tail si)
                                                      (aset rev-thread si tail)
                                                      (recur (inc i) si-last'))))]
                                 ;; Update parent, pred-arc, pred-dir, succ-num, last-succ along stem
                                 (aset succ-num u-in (int old-succ-num))
                                 (aset last-succ u-in (int final-last))
                                 (loop [i 1]
                                   (when (<= i k)
                                     (let [prev-s (aget stem-nodes (dec i))
                                           si     (aget stem-nodes i)]
                                       (aset parent si prev-s)
                                       (aset pred-arc si (aget stem-par-arc (dec i)))
                                       (aset pred-dir si (int (- (aget stem-par-dir (dec i)))))
                                       (aset succ-num si (int (- old-succ-num (aget stem-old-sz (dec i)))))
                                       (aset last-succ si (int final-last)))
                                     (recur (inc i))))
                                 final-last))
                             ;; 3. Attach re-rooted T2 ([u-in .. new-last]) right after v-in in T1
                             after-v (aget thread v-in)
                             p-dir   (int (if (== u-in (aget a-src in-arc)) 1 -1))]
                         (aset thread v-in (int u-in))
                         (aset rev-thread u-in (int v-in))
                         (aset thread new-last after-v)
                         (aset rev-thread after-v (int new-last))
                         (aset parent u-in (int v-in))
                         (aset pred-arc u-in (int in-arc))
                         (aset pred-dir u-in p-dir)
                         (loop [p v-in]
                           (when (not= p -1)
                             (aset succ-num p (int (+ (aget succ-num p) old-succ-num)))
                             (when (== (aget last-succ p) v-in)
                               (aset last-succ p (int new-last)))
                             (recur (aget parent p))))
                         ;; 4. Update potentials in T2 by constant shift sigma
                         (let [new-pi-u (- (aget pi v-in)
                                           (if (== p-dir 1)
                                             (aget a-cost in-arc)
                                             (- (aget a-cost in-arc))))
                               sigma    (- new-pi-u (aget pi u-in))]
                           (when-not (zero? sigma)
                             (loop [x u-in]
                               (aset pi x (+ (aget pi x) sigma))
                               (when (not= x new-last)
                                 (recur (aget thread x)))))))))]
             ;; Main Simplex Pivot Loop
             (loop [cursor 0]
               (if-let [[in-arc next-cur] (find-entering cursor)]
                 (let [in-st (aget a-state in-arc)
                       u-in  (if (== in-st 1) (aget a-src in-arc) (aget a-dst in-arc))
                       v-in  (if (== in-st 1) (aget a-dst in-arc) (aget a-src in-arc))
                       join  (find-join u-in v-in)
                       ;; Cunningham's strongly-feasible leaving rule:
                       ;; 1. Start with entering arc itself (result = 0)
                       ;; 2. Walk u-in -> join (strict < : closest to u-in wins ties)
                       [d1 r1 uo1]
                       (loop [x u-in best-d (aget a-cap in-arc) res 0 u-out -1]
                         (if (== x join)
                           [best-d res u-out]
                           (let [e  (aget pred-arc x)
                                 hr (if (== (aget pred-dir x) 1)
                                      (aget a-flow e)
                                      (- (aget a-cap e) (aget a-flow e)))]
                             (if (< hr best-d)
                               (recur (aget parent x) hr 1 x)
                               (recur (aget parent x) best-d res u-out)))))
                       ;; 3. Walk v-in -> join (<= : closest to join wins ties)
                       [delta res u-out]
                       (loop [x v-in best-d d1 r r1 uo uo1]
                         (if (== x join)
                           [best-d r uo]
                           (let [e  (aget pred-arc x)
                                 hr (if (== (aget pred-dir x) 1)
                                      (- (aget a-cap e) (aget a-flow e))
                                      (aget a-flow e))]
                             (if (<= hr best-d)
                               (recur (aget parent x) hr 2 x)
                               (recur (aget parent x) best-d r uo)))))]
                   ;; Augment flow along cycle when delta > 0
                   (when (pos? delta)
                     (let [df (if (== in-st 1) delta (- delta))]
                       (aset a-flow in-arc (+ (aget a-flow in-arc) df)))
                     (loop [x u-in]
                       (when (not= x join)
                         (let [e  (aget pred-arc x)
                               df (if (== (aget pred-dir x) 1) (- delta) delta)]
                           (aset a-flow e (+ (aget a-flow e) df)))
                         (recur (aget parent x))))
                     (loop [x v-in]
                       (when (not= x join)
                         (let [e  (aget pred-arc x)
                               df (if (== (aget pred-dir x) 1) delta (- delta))]
                           (aset a-flow e (+ (aget a-flow e) df)))
                         (recur (aget parent x)))))
                   ;; Update basis
                   (if (zero? res)
                     ;; Entering arc flipped directly between LOWER (+1) and UPPER (-1)
                     (do
                       (aset a-state in-arc (int (- in-st)))
                       (recur next-cur))
                     (let [leave-arc (aget pred-arc u-out)
                           leave-st  (int (if (zero? (aget a-flow leave-arc)) 1 -1))]
                       (aset a-state in-arc (int 0))
                       (aset a-state leave-arc leave-st)
                       (if (== res 1)
                         (pivot-tree! u-in v-in in-arc u-out)
                         (pivot-tree! v-in u-in in-arc u-out))
                       (recur next-cur))))
                 ;; Optimal: verify no artificial arc carries positive flow
                 (when (loop [i orig-cnt]
                         (if (< i total-arcs)
                           (if (zero? (aget a-flow i))
                             (recur (inc i))
                             false)
                           true))
                   (loop [i 0 flows (transient {}) total-cost 0]
                     (if (< i orig-cnt)
                       (let [f (aget a-flow i)]
                         (if (pos? f)
                           (let [{:keys [from to cost]} (nth arcs i)]
                             (recur (inc i)
                                    (assoc! flows [from to] f)
                                    (+ total-cost (* f cost))))
                           (recur (inc i) flows total-cost)))
                       {:cost total-cost :flows (persistent! flows)}))))))))))))
