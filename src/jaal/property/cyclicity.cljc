(ns jaal.property.cyclicity
  "Cycle detection, acyclicity checks, cycle bases, girth, and elementary
   simple cycle enumeration:

   - Directed cycle check: Kahn's topological sort
   - Undirected cycle check: iterative parent-tracking DFS
   - Directed elementary cycles: iterative Johnson's algorithm (`simple-cycles`)
   - Undirected fundamental cycle basis: BFS spanning-forest chords (`cycle-basis`)
   - Shortest cycle length: pruned per-vertex BFS (`girth`)"
  (:require [jaal.csr :as csr]
            [jaal.internal.queue :as q]
            [jaal.model :as model]
            [jaal.traversal.sort :as tsort]))

(defn- undirected-cyclic?
  [g]
  (let [out (:out-edges g)]
    (loop [remaining (keys (:nodes g))
           visited   #{}]
      (if-let [start (first remaining)]
        (if (contains? visited start)
          (recur (rest remaining) visited)
          (let [[found? vis']
                (loop [stack [[start ::none]]
                       vis   visited]
                  (if (empty? stack)
                    [false vis]
                    (let [[u parent] (peek stack)
                          rest-st    (pop stack)]
                      (if (contains? vis u)
                        (recur rest-st vis)
                        (let [vis1 (conj vis u)
                              [cyc? st']
                              (reduce (fn [[_ st] v]
                                        (cond
                                          (= v u)      (reduced [true st])
                                          (= v parent) [false st]
                                          (contains? vis1 v) (reduced [true st])
                                          :else        [false (conj st [v u])]))
                                      [false rest-st]
                                      (keys (get out u)))]
                          (if cyc?
                            [true vis1]
                            (recur st' vis1)))))))]
            (if found?
              true
              (recur (rest remaining) vis'))))
        false))))

(defn cyclic?
  "Returns `true` if `g` contains at least one cycle (including self-loops).

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (if (model/directed? g)
    (nil? (tsort/topological-sort g))
    (undirected-cyclic? g)))

(defn acyclic?
  "Returns `true` if `g` contains no cycles (logical complement of `cyclic?`).

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (not (cyclic? g)))

;; =============================================================================
;; Elementary Simple Cycles (Johnson's Algorithm, 1975)
;; =============================================================================

(defn- has-self-loop?
  [adj u]
  (boolean (some #(= % u) (nth adj u))))

(defn- least-nontrivial-scc
  "Finds the non-trivial SCC (size >= 2, or size 1 with a self-loop) in the
   induced subgraph on vertices `{start-s .. n-1}` that contains the smallest
   vertex index. Returns `[min-v scc-set]` or `nil` if none exists."
  [adj n start-s
   #?(:clj ^ints idx-arr :cljs idx-arr)
   #?(:clj ^ints low-arr :cljs low-arr)
   #?(:clj ^bytes on-stk :cljs on-stk)
   #?(:clj ^ints t-stk :cljs t-stk)
   #?(:clj ^ints v-stk :cljs v-stk)
   #?(:clj ^ints k-stk :cljs k-stk)]
  (let [n       (long n)
        start-s (long start-s)]
    (loop [i start-s]
      (when (< i n)
        (aset idx-arr i (int -1))
        (aset on-stk i (byte 0))
        (recur (inc i))))
    (loop [root     start-s
           timer    0
           best-min n
           best-scc nil]
      (if (< root n)
        (if (not= (aget idx-arr root) -1)
          (recur (inc root) timer best-min best-scc)
          (do
            (aset idx-arr root (int timer))
            (aset low-arr root (int timer))
            (aset on-stk root (byte 1))
            (aset t-stk 0 (int root))
            (aset v-stk 0 (int root))
            (aset k-stk 0 (int 0))
            (let [[tm' bm' bs']
                  (loop [sp  0
                         tsp 1
                         tm  (inc timer)
                         bm  best-min
                         bs  best-scc]
                    (if (>= sp 0)
                      (let [u    (aget v-stk sp)
                            k    (aget k-stk sp)
                            nbrs (nth adj u)]
                        (if (< k (count nbrs))
                          (let [v (long (nth nbrs k))]
                            (aset k-stk sp (int (inc k)))
                            (cond
                              (< v start-s)
                              (recur sp tsp tm bm bs)

                              (= (aget idx-arr v) -1)
                              (do
                                (aset idx-arr v (int tm))
                                (aset low-arr v (int tm))
                                (aset on-stk v (byte 1))
                                (aset t-stk tsp (int v))
                                (let [sp' (inc sp)]
                                  (aset v-stk sp' (int v))
                                  (aset k-stk sp' (int 0))
                                  (recur sp' (inc tsp) (inc tm) bm bs)))

                              (not= (aget on-stk v) 0)
                              (let [lu (aget low-arr u)
                                    iv (aget idx-arr v)]
                                (when (< iv lu)
                                  (aset low-arr u iv))
                                (recur sp tsp tm bm bs))

                              :else
                              (recur sp tsp tm bm bs)))
                          ;; Finished u
                          (let [sp' (dec sp)
                                lu  (aget low-arr u)]
                            (when (>= sp' 0)
                              (let [p  (aget v-stk sp')
                                    lp (aget low-arr p)]
                                (when (< lu lp)
                                  (aset low-arr p lu))))
                            (if (= lu (aget idx-arr u))
                              (let [[tsp' comp-set comp-min]
                                    (loop [tp (dec tsp) cs (transient #{}) cm n]
                                      (let [w   (aget t-stk tp)
                                            cs' (conj! cs w)
                                            cm' (if (< w cm) w cm)]
                                        (aset on-stk w (byte 0))
                                        (if (= w u)
                                          [tp (persistent! cs') cm']
                                          (recur (dec tp) cs' cm'))))
                                    nontrivial? (or (> (count comp-set) 1)
                                                    (has-self-loop? adj u))]
                                (if (and nontrivial? (< comp-min bm))
                                  (recur sp' tsp' tm comp-min comp-set)
                                  (recur sp' tsp' tm bm bs)))
                              (recur sp' tsp tm bm bs)))))
                      [tm bm bs]))]
              (recur (inc root) tm' bm' bs'))))
        (when (some? best-scc)
          [best-min best-scc])))))

(defn- unblock-iter
  [start blocked b-map]
  (loop [wl [start]
         bl blocked
         bm b-map]
    (if (empty? wl)
      [bl bm]
      (let [u   (peek wl)
            wl1 (pop wl)
            bl1 (disj bl u)
            bs  (get bm u)
            bm1 (dissoc bm u)
            wl2 (if (seq bs)
                  (reduce (fn [q x] (if (contains? bl1 x) (conj q x) q))
                          wl1
                          bs)
                  wl1)]
        (recur wl2 bl1 bm1)))))

(defn- johnson-circuit-from
  [nodes comp-adj s max-cycles init-cycles]
  (loop [frames  [[s (get comp-adj s) 0 false]]
         path    [s]
         blocked #{s}
         b-map   {}
         cycles  init-cycles]
    (if (or (empty? frames)
            (and (some? max-cycles) (>= (count cycles) max-cycles)))
      cycles
      (let [[v nbrs idx found?] (peek frames)]
        (if (< idx (count nbrs))
          (let [w       (nth nbrs idx)
                frames1 (conj (pop frames) [v nbrs (inc idx) found?])]
            (cond
              (= w s)
              (let [cyc     (mapv #(nth nodes %) path)
                    frames2 (conj (pop frames1) [v nbrs (inc idx) true])]
                (recur frames2 path blocked b-map (conj cycles cyc)))

              (not (contains? blocked w))
              (recur (conj frames1 [w (get comp-adj w) 0 false])
                     (conj path w)
                     (conj blocked w)
                     b-map
                     cycles)

              :else
              (recur frames1 path blocked b-map cycles)))
          ;; Finished exploring all neighbors of v
          (let [parent-frames (pop frames)
                path'         (pop path)]
            (if found?
              (let [[bl' bm']       (unblock-iter v blocked b-map)
                    parent-frames'  (if (seq parent-frames)
                                      (let [[pv pn pi _] (peek parent-frames)]
                                        (conj (pop parent-frames) [pv pn pi true]))
                                      parent-frames)]
                (recur parent-frames' path' bl' bm' cycles))
              (let [bm' (reduce (fn [bm w] (update bm w (fnil conj #{}) v))
                                b-map
                                nbrs)]
                (recur parent-frames path' blocked bm' cycles)))))))))

(defn simple-cycles
  "Enumerates all elementary (simple) directed cycles in `g` using Johnson's
   algorithm (1975), implemented iteratively for stack safety.

   Each cycle is returned as a vector of distinct vertex IDs `[v0 v1 ... vk]`
   in cycle order (without repeating `v0`; a self-loop is `[v0]`).

   `opts` (optional map):
   - `:max-cycles` — optional non-negative integer cap on the number of cycles
                     returned (default `nil`, meaning enumerate all cycles)

   Throws `ex-info` if `g` is undirected or `:max-cycles` is invalid.
   Time complexity: O((V + E)(C + 1)) where C is the number of cycles found."
  ([g] (simple-cycles g {}))
  ([g opts]
   (when-not (model/directed? g)
     (throw (ex-info "simple-cycles expects a directed graph" {:kind (:kind g)})))
   (let [max-cycles (:max-cycles opts)]
     (when (and (some? max-cycles) (not (and (integer? max-cycles) (>= max-cycles 0))))
       (throw (ex-info (str "Expected non-negative integer :max-cycles, got: "
                            (pr-str max-cycles))
                       {:max-cycles max-cycles})))
     (let [nodes (vec (keys (:nodes g)))
           n     (count nodes)]
       (if (or (zero? n) (and (some? max-cycles) (zero? max-cycles)))
         []
         (let [node->idx (into {} (map-indexed (fn [i u] [u i]) nodes))
               out-edges (:out-edges g)
               adj       (mapv (fn [u]
                                 (mapv #(get node->idx %) (keys (get out-edges u))))
                               nodes)
               idx-arr   (csr/make-ints n)
               low-arr   (csr/make-ints n)
               on-stk    (csr/make-bytes n)
               t-stk     (csr/make-ints n)
               v-stk     (csr/make-ints n)
               k-stk     (csr/make-ints n)]
           (loop [s      0
                  cycles []]
             (if (or (>= s n)
                     (and (some? max-cycles) (>= (count cycles) max-cycles)))
               cycles
               (if-let [[min-v comp-set] (least-nontrivial-scc adj n s
                                                               idx-arr low-arr on-stk
                                                               t-stk v-stk k-stk)]
                 (let [comp-adj (reduce (fn [m u]
                                          (assoc m u (filterv #(contains? comp-set %) (nth adj u))))
                                        {}
                                        comp-set)
                       cycles'  (johnson-circuit-from nodes comp-adj min-v max-cycles cycles)]
                   (recur (inc min-v) cycles'))
                 cycles)))))))))

;; =============================================================================
;; Fundamental Cycle Basis (Undirected BFS Spanning Forest)
;; =============================================================================

(defn- tree-cycle-for-chord
  "Reconstructs the fundamental simple cycle formed by adding non-tree edge
   `(u, v)` to the BFS spanning tree described by `parent` and `depth`."
  [parent depth u v]
  (loop [a     u
         b     v
         da    (long (get depth u))
         db    (long (get depth v))
         left  []
         right []]
    (cond
      (= a b)
      (into (conj left a) (rseq right))

      (> da db)
      (recur (get parent a) b (dec da) db (conj left a) right)

      (> db da)
      (recur a (get parent b) da (dec db) left (conj right b))

      :else
      (recur (get parent a) (get parent b) (dec da) (dec db)
             (conj left a) (conj right b)))))

(defn cycle-basis
  "Computes a fundamental cycle basis of undirected graph `g` using a BFS
   spanning forest (Paton / Stack-BFS).

   Returns a vector of simple cycles `[[v0 v1 ... vk] ...]` (distinct vertex IDs
   in cycle order; self-loops appear as `[v0]`). For a loopless undirected graph
   with `V` vertices, `E` edges, and `C` connected components, the basis contains
   exactly `E - V + C` cycles.

   Throws `ex-info` if `g` is directed.
   Time complexity: O(V * (E - V + C) + V + E)."
  [g]
  (when-not (model/undirected? g)
    (throw (ex-info "cycle-basis expects an undirected graph" {:kind (:kind g)})))
  (let [out-edges (:out-edges g)
        nodes     (keys (:nodes g))]
    (loop [rem    nodes
           parent {}
           depth  {}
           used   #{}
           basis  []]
      (if-let [root (first rem)]
        (if (contains? parent root)
          (recur (rest rem) parent depth used basis)
          (let [[p' d' u' b']
                (loop [queue (q/enqueue q/empty-queue root)
                       p     (assoc parent root nil)
                       d     (assoc depth root 0)
                       u-set used
                       bs    basis]
                  (if (q/empty? queue)
                    [p d u-set bs]
                    (let [u   (q/peek queue)
                          q1  (q/pop queue)
                          du  (long (get d u))
                          [q2 p2 d2 u2 bs2]
                          (reduce
                           (fn [[qq pp dd uu bbs] v]
                             (cond
                               (= v u)
                               (if (contains? uu #{u})
                                 [qq pp dd uu bbs]
                                 [qq pp dd (conj uu #{u}) (conj bbs [u])])

                               (not (contains? pp v))
                               [(q/enqueue qq v)
                                (assoc pp v u)
                                (assoc dd v (inc du))
                                (conj uu #{u v})
                                bbs]

                               (not (contains? uu #{u v}))
                               [qq pp dd (conj uu #{u v})
                                (conj bbs (tree-cycle-for-chord pp dd u v))]

                               :else
                               [qq pp dd uu bbs]))
                           [q1 p d u-set bs]
                           (keys (get out-edges u)))]
                      (recur q2 p2 d2 u2 bs2))))]
            (recur (rest rem) p' d' u' b')))
        basis))))

;; =============================================================================
;; Girth (Shortest Cycle Length)
;; =============================================================================

(defn- undirected-girth
  [g]
  (let [out-edges (:out-edges g)
        nodes     (keys (:nodes g))]
    (if (some (fn [u] (contains? (get out-edges u) u)) nodes)
      1
      (let [res (reduce
                 (fn [best start]
                   (if (and (some? best) (<= best 3))
                     (reduced best)
                     (loop [queue  (q/enqueue q/empty-queue start)
                            dist   {start 0}
                            parent {start nil}
                            b      best]
                       (if (q/empty? queue)
                         b
                         (let [u  (q/peek queue)
                               q1 (q/pop queue)
                               du (long (get dist u))]
                           (if (and (some? b) (>= (* 2 du) b))
                             b
                             (let [[q2 d2 p2 b2]
                                   (reduce
                                    (fn [[qq dd pp bb] v]
                                      (cond
                                        (not (contains? dd v))
                                        [(q/enqueue qq v)
                                         (assoc dd v (inc du))
                                         (assoc pp v u)
                                         bb]

                                        (not= v (get pp u))
                                        (let [cand (+ du (long (get dd v)) 1)]
                                          [qq dd pp (if (or (nil? bb) (< cand bb)) cand bb)])

                                        :else
                                        [qq dd pp bb]))
                                    [q1 dist parent b]
                                    (keys (get out-edges u)))]
                               (recur q2 d2 p2 b2))))))))
                 nil
                 nodes)]
        res))))

(defn- directed-girth
  [g]
  (let [out-edges (:out-edges g)
        nodes     (keys (:nodes g))]
    (if (some (fn [u] (contains? (get out-edges u) u)) nodes)
      1
      (reduce
       (fn [best start]
         (if (and (some? best) (<= best 2))
           (reduced best)
           (loop [queue (q/enqueue q/empty-queue start)
                  dist  {start 0}]
             (if (q/empty? queue)
               best
               (let [u  (q/peek queue)
                     q1 (q/pop queue)
                     du (long (get dist u))]
                 (if (and (some? best) (>= (inc du) best))
                   best
                   (let [[found q2 d2]
                         (reduce
                          (fn [[_ qq dd] v]
                            (cond
                              (= v start)
                              (reduced [(inc du) qq dd])

                              (not (contains? dd v))
                              [nil (q/enqueue qq v) (assoc dd v (inc du))]

                              :else
                              [nil qq dd]))
                          [nil q1 dist]
                          (keys (get out-edges u)))]
                     (if (some? found)
                       (if (or (nil? best) (< found best)) found best)
                       (recur q2 d2)))))))))
       nil
       nodes))))

(defn girth
  "Computes the girth of `g` — the length (number of edges) of the shortest
   cycle in `g`, or `nil` if `g` is acyclic. Works for both undirected and
   directed graphs (a self-loop has girth `1`).

   Time complexity: O(V * (V + E)) worst case (pruned early via current best)."
  [g]
  (if (model/directed? g)
    (directed-girth g)
    (undirected-girth g)))
