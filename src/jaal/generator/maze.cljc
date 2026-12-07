(ns jaal.generator.maze
  "Perfect maze generators on 2D grids (all 12 classical algorithms).

   Every generator returns `{:graph <undirected Graph> :rows rows :cols cols}`
   where nodes are `0..(rows*cols - 1)` (`r * cols + c`) and edges represent
   carved passages forming an exact spanning tree of the grid.

   All generators are 100% pure `.cljc`, iterative/stack-safe where applicable,
   and deterministic when `:seed` is provided in `opts`."
  (:require [jaal.disjoint-set :as ds]
            [jaal.internal.pairing-heap :as pq]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

;; =============================================================================
;; Shared Grid & PRNG Helpers
;; =============================================================================

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

(defn- cell-id [r c cols] (+ (* r cols) c))
(defn- id->rc [id cols] [(quot id cols) (rem id cols)])

(defn- empty-maze
  [rows cols]
  (let [n (if (and (pos? rows) (pos? cols)) (* rows cols) 0)]
    {:graph (reduce (fn [g i] (model/add-node g i)) (model/undirected) (range n))
     :rows  (max 0 rows)
     :cols  (max 0 cols)}))

(defn- grid-neighbors
  [id rows cols]
  (let [[r c] (id->rc id cols)]
    (cond-> []
      (pos? r)        (conj (cell-id (dec r) c cols))
      (< (inc r) rows) (conj (cell-id (inc r) c cols))
      (pos? c)        (conj (cell-id r (dec c) cols))
      (< (inc c) cols) (conj (cell-id r (inc c) cols)))))

(defn- all-grid-edges
  [rows cols]
  (vec (concat
        (for [r (range rows) c (range (dec cols))]
          [(cell-id r c cols) (cell-id r (inc c) cols)])
        (for [r (range (dec rows)) c (range cols)]
          [(cell-id r c cols) (cell-id (inc r) c cols)]))))

;; =============================================================================
;; 1. Binary Tree
;; =============================================================================

(defn binary-tree
  "Generates a perfect maze using the Binary Tree algorithm (fast O(R*C) with
   diagonal bias `:bias` in `#{:ne :nw :se :sw}`, default `:ne`)."
  ([rows cols] (binary-tree rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [bias   (get opts :bias :ne)
           [dr dc] (case bias
                     :ne [-1 1]
                     :nw [-1 -1]
                     :se [1 1]
                     :sw [1 -1]
                     (throw (ex-info (str "Unknown :bias: " (pr-str bias)) {:bias bias})))
           base   (empty-maze rows cols)
           [g' _] (reduce (fn [[g st] [r c]]
                            (let [u    (cell-id r c cols)
                                  nr   (+ r dr)
                                  nc   (+ c dc)
                                  cands (cond-> []
                                          (and (>= nr 0) (< nr rows)) (conj (cell-id nr c cols))
                                          (and (>= nc 0) (< nc cols)) (conj (cell-id r nc cols)))]
                              (if (empty? cands)
                                [g st]
                                (let [[v st'] (rng/rand-nth st cands)]
                                  [(model/add-edge g u v 1) st']))))
                          [(:graph base) (init-rng opts)]
                          (for [r (range rows) c (range cols)] [r c]))]
       (assoc base :graph g')))))

;; =============================================================================
;; 2. Sidewinder
;; =============================================================================

(defn sidewinder
  "Generates a perfect maze using the Sidewinder algorithm (O(R*C), horizontal
   runs with vertical north links)."
  ([rows cols] (sidewinder rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base   (empty-maze rows cols)
           [g' _] (reduce (fn [[g st] r]
                            (loop [c   0
                                   run []
                                   cur g
                                   s   st]
                              (if (>= c cols)
                                [cur s]
                                (let [u           (cell-id r c cols)
                                      run'        (conj run u)
                                      at-east?    (= c (dec cols))
                                      at-north?   (zero? r)
                                      [coin s1]   (if (or at-east? at-north?)
                                                    [0 s]
                                                    (rng/next-int s 2))
                                      close-run?  (or at-east? (and (not at-north?) (zero? coin)))]
                                  (if close-run?
                                    (if at-north?
                                      (recur (inc c) [] cur s1)
                                      (let [[pick s2] (rng/rand-nth s1 run')
                                            north     (- pick cols)]
                                        (recur (inc c) [] (model/add-edge cur pick north 1) s2)))
                                    (recur (inc c) run' (model/add-edge cur u (inc u) 1) s1))))))
                          [(:graph base) (init-rng opts)]
                          (range rows))]
       (assoc base :graph g')))))

;; =============================================================================
;; 3. Recursive Backtracker (Iterative Randomized DFS)
;; =============================================================================

(defn recursive-backtracker
  "Generates a perfect maze using an iterative stack-based Recursive Backtracker
   (randomized DFS; produces long winding corridors)."
  ([rows cols] (recursive-backtracker rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base      (empty-maze rows cols)
           n         (* rows cols)
           [start s0] (rng/next-int (init-rng opts) n)]
       (loop [stack   [start]
              visited #{start}
              g       (:graph base)
              st      s0]
         (if (empty? stack)
           (assoc base :graph g)
           (let [u     (peek stack)
                 unvis (filterv #(not (contains? visited %)) (grid-neighbors u rows cols))]
             (if (empty? unvis)
               (recur (pop stack) visited g st)
               (let [[v st'] (rng/rand-nth st unvis)]
                 (recur (conj stack v)
                        (conj visited v)
                        (model/add-edge g u v 1)
                        st'))))))))))

;; =============================================================================
;; 4. Hunt-and-Kill
;; =============================================================================

(defn hunt-and-kill
  "Generates a perfect maze using the Hunt-and-Kill algorithm (random walks
   followed by scanning for an unvisited cell adjacent to the visited region)."
  ([rows cols] (hunt-and-kill rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base      (empty-maze rows cols)
           n         (* rows cols)
           [start s0] (rng/next-int (init-rng opts) n)]
       (loop [curr    start
              visited #{start}
              g       (:graph base)
              st      s0]
         (if (= (count visited) n)
           (assoc base :graph g)
           (let [unvis (filterv #(not (contains? visited %)) (grid-neighbors curr rows cols))]
             (if (seq unvis)
               (let [[v st'] (rng/rand-nth st unvis)]
                 (recur v (conj visited v) (model/add-edge g curr v 1) st'))
               ;; Hunt phase: find first unvisited cell with a visited neighbor
               (let [found (some (fn [u]
                                   (when-not (contains? visited u)
                                     (let [vn (filterv #(contains? visited %) (grid-neighbors u rows cols))]
                                       (when (seq vn) [u vn]))))
                                 (range n))]
                 (if-let [[u vnbrs] found]
                   (let [[v st'] (rng/rand-nth st vnbrs)]
                     (recur u (conj visited u) (model/add-edge g u v 1) st'))
                   (assoc base :graph g)))))))))))

;; =============================================================================
;; 5. Aldous-Broder (Uniform Spanning Tree via Random Walk)
;; =============================================================================

(defn aldous-broder
  "Generates an unbiased uniform spanning-tree maze via the Aldous-Broder
   random walk algorithm."
  ([rows cols] (aldous-broder rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base      (empty-maze rows cols)
           n         (* rows cols)
           [start s0] (rng/next-int (init-rng opts) n)]
       (loop [curr    start
              visited #{start}
              g       (:graph base)
              st      s0]
         (if (= (count visited) n)
           (assoc base :graph g)
           (let [[nxt st'] (rng/rand-nth st (grid-neighbors curr rows cols))]
             (if (contains? visited nxt)
               (recur nxt visited g st')
               (recur nxt (conj visited nxt) (model/add-edge g curr nxt 1) st')))))))))

;; =============================================================================
;; 6. Wilson's Algorithm (Uniform Spanning Tree via Loop-Erased Random Walk)
;; =============================================================================

(defn wilson
  "Generates an unbiased uniform spanning-tree maze using Wilson's loop-erased
   random walk algorithm."
  ([rows cols] (wilson rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base      (empty-maze rows cols)
           n         (* rows cols)
           [root s0] (rng/next-int (init-rng opts) n)]
       (loop [in-tree #{root}
              rem-idx 0
              g       (:graph base)
              st      s0]
         (if (= (count in-tree) n)
           (assoc base :graph g)
           (let [start (loop [i rem-idx]
                         (if (contains? in-tree i) (recur (inc i)) i))
                 [next-step st']
                 (loop [u   start
                        nxt {}
                        s   st]
                   (if (contains? in-tree u)
                     [nxt s]
                     (let [[v s'] (rng/rand-nth s (grid-neighbors u rows cols))]
                       (recur v (assoc nxt u v) s'))))
                 [in-tree' g']
                 (loop [u   start
                        it  in-tree
                        cur g]
                   (if (contains? it u)
                     [it cur]
                     (let [v (get next-step u)]
                       (recur v (conj it u) (model/add-edge cur u v 1)))))]
             (recur in-tree' (inc start) g' st'))))))))

;; =============================================================================
;; 7. Randomized Kruskal's Algorithm
;; =============================================================================

(defn kruskal
  "Generates a perfect maze using randomized Kruskal's algorithm with Disjoint Set."
  ([rows cols] (kruskal rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base        (empty-maze rows cols)
           n           (* rows cols)
           [edges _]   (rng/shuffle (init-rng opts) (all-grid-edges rows cols))
           dsu0        (reduce ds/add (ds/disjoint-set) (range n))
           [g' _]      (reduce (fn [[g dsu] [u v]]
                                 (let [[dsu1 conn?] (ds/connected? dsu u v)]
                                   (if conn?
                                     [g dsu1]
                                     [(model/add-edge g u v 1) (ds/union dsu1 u v)])))
                               [(:graph base) dsu0]
                               edges)]
       (assoc base :graph g')))))

;; =============================================================================
;; 8 & 9. Randomized Prim's (Simplified & True Weighted)
;; =============================================================================

(defn prim-simplified
  "Generates a perfect maze using Simplified Prim's algorithm (picks a random
   frontier cell adjacent to the tree)."
  ([rows cols] (prim-simplified rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base      (empty-maze rows cols)
           n         (* rows cols)
           [start s0] (rng/next-int (init-rng opts) n)
           front0    (set (grid-neighbors start rows cols))]
       (loop [in-tree  #{start}
              frontier front0
              g        (:graph base)
              st       s0]
         (if (empty? frontier)
           (assoc base :graph g)
           (let [[u st1] (rng/rand-nth st (vec frontier))
                 tnbrs   (filterv #(contains? in-tree %) (grid-neighbors u rows cols))
                 [v st2] (rng/rand-nth st1 tnbrs)
                 it'     (conj in-tree u)
                 fr'     (reduce (fn [f nb]
                                   (if (contains? it' nb) f (conj f nb)))
                                 (disj frontier u)
                                 (grid-neighbors u rows cols))]
             (recur it' fr' (model/add-edge g u v 1) st2))))))))

(defn prim-true
  "Generates a perfect maze using True Prim's algorithm (assigns each grid edge
   a random weight and extracts the MST via Pairing Heap)."
  ([rows cols] (prim-true rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base      (empty-maze rows cols)
           n         (* rows cols)
           [start s0] (rng/next-int (init-rng opts) n)
           [h0 s1]   (reduce (fn [[h s] nb]
                               (let [[w s'] (rng/next-u32 s)]
                                 [(pq/push h [w start nb]) s']))
                             [(pq/heap) s0]
                             (grid-neighbors start rows cols))]
       (loop [in-tree #{start}
              heap    h0
              g       (:graph base)
              st      s1]
         (if-let [[[_ u v] rest-h] (pq/pop heap)]
           (if (contains? in-tree v)
             (recur in-tree rest-h g st)
             (let [it'     (conj in-tree v)
                   [h' st'] (reduce (fn [[h s] nb]
                                      (if (contains? it' nb)
                                        [h s]
                                        (let [[w s'] (rng/next-u32 s)]
                                          [(pq/push h [w v nb]) s'])))
                                    [rest-h st]
                                    (grid-neighbors v rows cols))]
               (recur it' h' (model/add-edge g u v 1) st')))
           (assoc base :graph g)))))))

;; =============================================================================
;; 10. Eller's Algorithm (Row-by-Row Streaming)
;; =============================================================================

(defn- merge-row-sets
  [row-sets from-id to-id]
  (mapv #(if (= % from-id) to-id %) row-sets))

(defn ellers
  "Generates a perfect maze using Eller's row-by-row set-merging algorithm
   (O(R*C) time, O(C) working state)."
  ([rows cols] (ellers rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base (empty-maze rows cols)]
       (loop [r        0
              row-sets (vec (repeat cols nil))
              next-sid 0
              g        (:graph base)
              st       (init-rng opts)]
         (if (>= r rows)
           (assoc base :graph g)
           ;; 1. Assign fresh set IDs to unassigned cells in this row
           (let [[sets1 next-sid1]
                 (reduce (fn [[rs nsid] c]
                           (if (some? (nth rs c))
                             [rs nsid]
                             [(assoc rs c nsid) (inc nsid)]))
                         [row-sets next-sid]
                         (range cols))
                 last-row? (= r (dec rows))
                 ;; 2. Horizontally merge adjacent cells from different sets
                 [sets2 g1 st1]
                 (loop [c  0
                        rs sets1
                        cg g
                        s  st]
                   (if (>= c (dec cols))
                     [rs cg s]
                     (let [s1 (nth rs c)
                           s2 (nth rs (inc c))]
                       (if (= s1 s2)
                         (recur (inc c) rs cg s)
                         (let [[coin s'] (if last-row? [1 s] (rng/next-int s 2))]
                           (if (pos? coin)
                             (recur (inc c)
                                    (merge-row-sets rs s2 s1)
                                    (model/add-edge cg (cell-id r c cols) (cell-id r (inc c) cols) 1)
                                    s')
                             (recur (inc c) rs cg s')))))))]
             (if last-row?
               (assoc base :graph g1)
               ;; 3. For each set in this row, carve >= 1 vertical passage downward
               (let [by-set (reduce (fn [m c]
                                      (update m (nth sets2 c) (fnil conj []) c))
                                    {}
                                    (range cols))
                     [next-row g2 st2]
                     (reduce-kv
                      (fn [[nr cg s] sid col-list]
                        (let [[shuf s1] (rng/shuffle s col-list)
                              ;; Always carve the first, then randomly carve remaining
                              c0        (first shuf)
                              nr0       (assoc nr c0 sid)
                              cg0       (model/add-edge cg (cell-id r c0 cols) (cell-id (inc r) c0 cols) 1)]
                          (reduce (fn [[nra cga sa] c]
                                    (let [[coin sa'] (rng/next-int sa 2)]
                                      (if (pos? coin)
                                        [(assoc nra c sid)
                                         (model/add-edge cga (cell-id r c cols) (cell-id (inc r) c cols) 1)
                                         sa']
                                        [nra cga sa'])))
                                  [nr0 cg0 s1]
                                  (rest shuf))))
                      [(vec (repeat cols nil)) g1 st1]
                      by-set)]
                 (recur (inc r) next-row next-sid1 g2 st2))))))))))

;; =============================================================================
;; 11. Growing Tree
;; =============================================================================

(defn growing-tree
  "Generates a perfect maze using the Growing Tree algorithm.

   `opts`:
   - `:selection` — how to pick from the active cell list:
     - `:newest` (default, behaves like Recursive Backtracker)
     - `:oldest` (BFS-like texture)
     - `:random` (behaves like Simplified Prim's)
     - `:middle`
     - `:newest-random` (50/50 mix of `:newest` and `:random`)
   - `:seed` — optional integer seed"
  ([rows cols] (growing-tree rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [sel       (get opts :selection :newest)
           _         (when-not (contains? #{:newest :oldest :random :middle :newest-random} sel)
                       (throw (ex-info (str "Unknown :selection: " (pr-str sel)) {:selection sel})))
           base      (empty-maze rows cols)
           n         (* rows cols)
           [start s0] (rng/next-int (init-rng opts) n)]
       (loop [active  [start]
              visited #{start}
              g       (:graph base)
              st      s0]
         (if (empty? active)
           (assoc base :graph g)
           (let [k          (count active)
                 [idx st1]  (case sel
                              :newest        [(dec k) st]
                              :oldest        [0 st]
                              :middle        [(quot k 2) st]
                              :random        (rng/next-int st k)
                              :newest-random (let [[c s'] (rng/next-int st 2)]
                                               (if (zero? c) [(dec k) s'] (rng/next-int s' k))))
                 u          (nth active idx)
                 unvis      (filterv #(not (contains? visited %)) (grid-neighbors u rows cols))]
             (if (empty? unvis)
               (let [active' (into (subvec active 0 idx) (subvec active (inc idx)))]
                 (recur active' visited g st1))
               (let [[v st2] (rng/rand-nth st1 unvis)]
                 (recur (conj active v)
                        (conj visited v)
                        (model/add-edge g u v 1)
                        st2))))))))))

;; =============================================================================
;; 12. Recursive Division
;; =============================================================================

(defn- divide-region
  [g r0 r1 c0 c1 cols st]
  (let [h (inc (- r1 r0))
        w (inc (- c1 c0))]
    (cond
      (and (= h 1) (= w 1))
      [g st]

      (= h 1)
      [(reduce (fn [cg c] (model/add-edge cg (cell-id r0 c cols) (cell-id r0 (inc c) cols) 1))
               g
               (range c0 c1))
       st]

      (= w 1)
      [(reduce (fn [cg r] (model/add-edge cg (cell-id r c0 cols) (cell-id (inc r) c0 cols) 1))
               g
               (range r0 r1))
       st]

      :else
      (let [[horiz? st1] (cond
                           (> h w) [true st]
                           (> w h) [false st]
                           :else   (let [[c s'] (rng/next-int st 2)] [(zero? c) s']))]
        (if horiz?
          (let [[dr st2] (rng/next-int st1 (dec h))
                sr       (+ r0 dr)
                [dc st3] (rng/next-int st2 w)
                pc       (+ c0 dc)
                g1       (model/add-edge g (cell-id sr pc cols) (cell-id (inc sr) pc cols) 1)
                [g2 st4] (divide-region g1 r0 sr c0 c1 cols st3)]
            (divide-region g2 (inc sr) r1 c0 c1 cols st4))
          (let [[dc st2] (rng/next-int st1 (dec w))
                sc       (+ c0 dc)
                [dr st3] (rng/next-int st2 h)
                pr       (+ r0 dr)
                g1       (model/add-edge g (cell-id pr sc cols) (cell-id pr (inc sc) cols) 1)
                [g2 st4] (divide-region g1 r0 r1 c0 sc cols st3)]
            (divide-region g2 r0 r1 (inc sc) c1 cols st4)))))))

(defn recursive-division
  "Generates a perfect maze using Recursive Division (fractal room-and-passage
   subdivision forming an exact spanning tree)."
  ([rows cols] (recursive-division rows cols {}))
  ([rows cols opts]
   (if (or (<= rows 0) (<= cols 0))
     (empty-maze rows cols)
     (let [base   (empty-maze rows cols)
           [g' _] (divide-region (:graph base) 0 (dec rows) 0 (dec cols) cols (init-rng opts))]
       (assoc base :graph g')))))
