(ns jaal.property.cyclicity
  "Cycle detection, acyclicity checks, and elementary simple cycle enumeration:

   - Directed cycle check: Kahn's topological sort
   - Undirected cycle check: iterative parent-tracking DFS
   - Directed elementary cycles: iterative Johnson's algorithm (`simple-cycles`)"
  (:require [jaal.csr :as csr]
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
  [adj ^long n ^long start-s]
  (let [#?(:clj ^ints idx-arr :cljs idx-arr) (csr/make-ints n)
        #?(:clj ^ints low-arr :cljs low-arr) (csr/make-ints n)
        #?(:clj ^bytes on-stk :cljs on-stk)  (csr/make-bytes n)
        #?(:clj ^ints t-stk :cljs t-stk)     (csr/make-ints n)
        #?(:clj ^ints v-stk :cljs v-stk)     (csr/make-ints n)
        #?(:clj ^ints k-stk :cljs k-stk)     (csr/make-ints n)]
    (loop [i start-s]
      (when (< i n)
        (aset idx-arr i (int -1))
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
                               nodes)]
           (loop [s      0
                  cycles []]
             (if (or (>= s n)
                     (and (some? max-cycles) (>= (count cycles) max-cycles)))
               cycles
               (if-let [[min-v comp-set] (least-nontrivial-scc adj n s)]
                 (let [comp-adj (reduce (fn [m u]
                                          (assoc m u (filterv #(contains? comp-set %) (nth adj u))))
                                        {}
                                        comp-set)
                       cycles'  (johnson-circuit-from nodes comp-adj min-v max-cycles cycles)]
                   (recur (inc min-v) cycles'))
                 cycles)))))))))
