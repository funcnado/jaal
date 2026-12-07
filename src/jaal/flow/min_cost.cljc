(ns jaal.flow.min-cost
  "Minimum-Cost Flow algorithms for directed capacitated networks with node
   supplies/demands (`demand < 0` = supply, `demand > 0` = demand):
   - `successive-shortest-path`: Johnson potentials + Dijkstra augmenting paths
   - `network-simplex`: Primal Spanning-Tree Network Simplex"
  (:require [jaal.internal.pairing-heap :as pq]
            [jaal.internal.queue :as q]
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
  (when-not (model/directed? g)
    (throw (ex-info (str fn-name " expects a directed graph")
                    {:kind (:kind g)}))))

(defn- extract-problem
  [g demand-fn capacity-fn cost-fn]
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
     :arcs    arcs}))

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
  "Computes initial vertex potentials via Bellman-Ford from `::src` when
   negative-cost arcs exist. Returns `{node pi}`, or `:negative-cycle`."
  [arcs nodes]
  (let [n (count nodes)]
    (loop [i  0
           pi {::src 0}]
      (let [[pi' changed?]
            (reduce (fn [[p ch?] {:keys [from to rem cost]}]
                      (if (and (pos? rem) (contains? p from))
                        (let [cand (+ (get p from) cost)
                              cur  (get p to)]
                          (if (or (nil? cur) (< cand cur))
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
       (if (zero? supply)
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
;; Primal Network Simplex
;; =============================================================================

(defn- compute-tree-info
  "BFS from `::root` over spanning-tree arcs, computing node potentials `pi`,
   `depth`, `parent-node`, and `parent-arc` (with direction flag `:up-forward?`
   meaning the tree arc goes from parent -> child)."
  [arcs tree-arc-idxs]
  (let [t-adj (reduce (fn [m idx]
                        (let [{:keys [from to]} (nth arcs idx)]
                          (-> m
                              (update from (fnil conj []) [to idx true])
                              (update to (fnil conj []) [from idx false]))))
                      {}
                      tree-arc-idxs)]
    (loop [frontier (q/enqueue q/empty-queue ::root)
           pi       {::root 0}
           depth    {::root 0}
           parent   {}
           visited  #{::root}]
      (if-let [[u rest-q] (q/dequeue frontier)]
        (let [pu (get pi u)
              du (get depth u)
              [q' pi' d' par' vis']
              (reduce (fn [[qa pia da para visa] [v idx fwd?]]
                        (if (contains? visa v)
                          [qa pia da para visa]
                          (let [c  (:cost (nth arcs idx))
                                pv (if fwd? (+ pu c) (- pu c))]
                            [(q/enqueue qa v)
                             (assoc pia v pv)
                             (assoc da v (inc du))
                             (assoc para v {:node u :arc idx :fwd? fwd?})
                             (conj visa v)])))
                      [rest-q pi depth parent visited]
                      (get t-adj u))]
          (recur q' pi' d' par' vis'))
        {:pi pi :depth depth :parent parent}))))

(defn- find-entering-arc
  "Bland's rule pricing: returns the lowest-index non-tree arc violating
   optimality (reduced cost < 0 for :lower, > 0 for :upper), or `nil` if optimal."
  [arcs pi]
  (let [m (count arcs)]
    (loop [i 0]
      (when (< i m)
        (let [{:keys [from to cost state]} (nth arcs i)]
          (if (= state :tree)
            (recur (inc i))
            (let [rc (+ cost (get pi from 0) (- (get pi to 0)))]
              (if (or (and (= state :lower) (neg? rc))
                      (and (= state :upper) (pos? rc)))
                i
                (recur (inc i))))))))))

(defn- trace-tree-cycle
  "Traces the unique cycle in the spanning tree connecting `u` and `v`.
   Returns a vector of `{:arc idx, :dir +1|-1}` describing how flow changes on
   each tree arc when pushing `+delta` along `u -> v` (i.e., moving from `v` back
   to `u` along the tree)."
  [depth parent u v]
  ;; Walk both u and v up to their LCA:
  ;; Path from v -> lca follows child->parent edges; path from lca -> u follows parent->child edges.
  (loop [cu    u
         cv    v
         du    (get depth u)
         dv    (get depth v)
         v-up  []
         u-up  []]
    (cond
      (> dv du)
      (let [{:keys [node arc fwd?]} (get parent cv)]
        ;; Moving cv -> node: if arc is node->cv (fwd?=true), moving against arc => dir -1
        (recur cu node du (dec dv)
               (conj v-up {:arc arc :dir (if fwd? -1 1)})
               u-up))

      (> du dv)
      (let [{:keys [node arc fwd?]} (get parent cu)]
        ;; Moving node -> cu: if arc is node->cu (fwd?=true), moving along arc => dir +1
        (recur node cv (dec du) dv
               v-up
               (conj u-up {:arc arc :dir (if fwd? 1 -1)})))

      (not= cu cv)
      (let [{nu :node au :arc fu :fwd?} (get parent cu)
            {nv :node av :arc fv :fwd?} (get parent cv)]
        (recur nu nv (dec du) (dec dv)
               (conj v-up {:arc av :dir (if fv -1 1)})
               (conj u-up {:arc au :dir (if fu 1 -1)})))

      :else
      (into v-up (rseq u-up)))))

(defn network-simplex
  "Solves the Minimum-Cost Flow problem on directed graph `g` using Primal
   Spanning-Tree Network Simplex with Bland's anti-cycling pricing rule.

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
       (if (zero? supply)
         {:cost 0 :flows {}}
         (let [n         (count demands)
               max-cost  (reduce (fn [s a] (+ s (abs (:cost a)))) 1 arcs)
               big-m     (* (inc n) max-cost)
               big-cap   (+ supply (reduce + 1 (map :cap arcs)))
               orig-cnt  (count arcs)
               init-orig (mapv (fn [a] (assoc a :flow 0 :state :lower :orig? true)) arcs)
               [all-arcs init-tree]
               (reduce-kv (fn [[as ts] u d]
                            (let [idx (count as)
                                  arc (if (<= d 0)
                                        {:from u :to ::root :cap big-cap :cost big-m
                                         :flow (- d) :state :tree :orig? false}
                                        {:from ::root :to u :cap big-cap :cost big-m
                                         :flow d :state :tree :orig? false})]
                              [(conj as arc) (conj ts idx)]))
                          [init-orig #{}]
                          demands)]
           (loop [cur-arcs all-arcs
                  tree-set init-tree]
             (let [{:keys [pi depth parent]} (compute-tree-info cur-arcs tree-set)]
               (if-let [enter-idx (find-entering-arc cur-arcs pi)]
                 (let [enter-arc (nth cur-arcs enter-idx)
                       inc-flow? (= :lower (:state enter-arc))
                       ;; Cycle oriented in the direction flow increases
                       e-step    {:arc enter-idx :dir (if inc-flow? 1 -1)}
                       t-steps   (if inc-flow?
                                   (trace-tree-cycle depth parent (:from enter-arc) (:to enter-arc))
                                   (trace-tree-cycle depth parent (:to enter-arc) (:from enter-arc)))
                       cycle     (into [e-step] t-steps)
                       ;; Ratio test: find minimum headroom and leaving arc (prefer earliest blocker)
                       [delta leave-idx leave-dir]
                       (reduce (fn [[best-d l-idx _l-dir :as best] {:keys [arc dir]}]
                                 (let [{:keys [flow cap]} (nth cur-arcs arc)
                                       headroom (if (= dir 1) (- cap flow) flow)]
                                   (if (or (nil? best-d)
                                           (< headroom best-d)
                                           ;; Prefer artificial/lower index deterministically on tie
                                           (and (= headroom best-d) (< arc l-idx)))
                                     [headroom arc dir]
                                     best)))
                               [nil nil nil]
                               cycle)
                       ;; Update flows along cycle
                       arcs1     (reduce (fn [as {:keys [arc dir]}]
                                           (update-in as [arc :flow] + (* dir delta)))
                                         cur-arcs
                                         cycle)]
                   (if (= leave-idx enter-idx)
                     ;; Entering arc flipped directly between :lower and :upper
                     (let [new-st (if inc-flow? :upper :lower)]
                       (recur (assoc-in arcs1 [enter-idx :state] new-st) tree-set))
                     ;; Pivot: enter-idx enters tree, leave-idx leaves to :lower or :upper
                     (let [leave-st (if (= leave-dir 1) :upper :lower)
                           arcs2    (-> arcs1
                                        (assoc-in [enter-idx :state] :tree)
                                        (assoc-in [leave-idx :state] leave-st))
                           tree'    (-> tree-set (disj leave-idx) (conj enter-idx))]
                       (recur arcs2 tree'))))
                 ;; Optimal: verify no artificial arc carries positive flow
                 (let [art-arcs (subvec cur-arcs orig-cnt)]
                   (when (every? #(zero? (:flow %)) art-arcs)
                     (let [orig-final (subvec cur-arcs 0 orig-cnt)
                           flows      (reduce (fn [m {:keys [from to flow]}]
                                                (if (pos? flow) (assoc m [from to] flow) m))
                                              {}
                                              orig-final)
                           cost       (reduce (fn [c {:keys [flow cost]}]
                                                (+ c (* flow cost)))
                                              0
                                              orig-final)]
                       {:cost cost :flows flows}))))))))))))
