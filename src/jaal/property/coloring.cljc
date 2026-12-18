(ns jaal.property.coloring
  "Graph vertex coloring algorithms:
   - `coloring-greedy`: Welsh-Powell degree-ordered greedy coloring (O(V^2))
   - `coloring-sdl`: Smallest-Degree-Last greedy coloring (O(V + E))
   - `coloring-dsatur`: DSatur saturation-degree heuristic (O(V^2))
   - `coloring-exact`: Exact branch-and-bound backtracking with optional `:timeout-ms`
   - `chordal-coloring`: Linear-time exact coloring for chordal graphs (O(V + E))
   - `valid-coloring?`: Verifies that a coloring map is proper

   Colors are positive integers starting at `1`. Works on both undirected and
   directed graphs (treating edges symmetrically). Graphs containing self-loops
   have no proper coloring and return `nil`."
  (:require [jaal.model :as model]
            [jaal.property.structure :as structure]))

(defn- now-ms
  []
  #?(:clj  (System/currentTimeMillis)
     :cljs (.now js/Date)))

(defn- symmetric-adj
  "Returns `[adj has-self-loop?]` where `adj` is `{u #{neighbors}}`."
  [g]
  (let [undir? (model/undirected? g)]
    (reduce-kv
     (fn [[m loop?] u _]
       (let [out-n (keys (get-in g [:out-edges u]))
             nbrs  (if undir?
                     (set out-n)
                     (into (set out-n) (keys (get-in g [:in-edges u]))))]
         [(assoc m u (disj nbrs u)) (or loop? (contains? nbrs u))]))
     [{} false]
     (:nodes g))))

(defn- smallest-available-color
  [forbidden]
  (loop [c 1]
    (if (contains? forbidden c)
      (recur (inc c))
      c)))

(defn valid-coloring?
  "Returns `true` if `colors` maps every node in `g` to a color such that no
   two adjacent nodes (including self-loops) share the same color."
  [g colors]
  (and (map? colors)
       (= (count colors) (model/order g))
       (every? #(contains? colors %) (keys (:nodes g)))
       (every? (fn [[u nbrs]]
                 (let [cu (get colors u)]
                   (every? (fn [v] (not= cu (get colors v))) (keys nbrs))))
               (:out-edges g))))

;; =============================================================================
;; Greedy Coloring (Welsh-Powell)
;; =============================================================================

(defn- greedy-color-in-order
  [adj ordered]
  (let [[cols max-c]
        (reduce (fn [[cm mc] u]
                  (let [used (reduce (fn [s v]
                                       (if-let [cv (get cm v)] (conj s cv) s))
                                     #{}
                                     (get adj u))
                        c    (smallest-available-color used)]
                    [(assoc cm u c) (max mc c)]))
                [{} 0]
                ordered)]
    {:chromatic-number max-c
     :colors           cols}))

(defn coloring-greedy
  "Computes a proper vertex coloring using Welsh-Powell (descending degree)
   greedy ordering.

   Returns `{:chromatic-number k :colors {node color ...}}`, or `nil` if `g`
   contains a self-loop.
   Time complexity: O(V^2)."
  [g]
  (let [[adj loop?] (symmetric-adj g)]
    (when-not loop?
      (if (empty? adj)
        {:chromatic-number 0 :colors {}}
        (let [ordered (sort-by (fn [u] (- (count (get adj u)))) (keys adj))]
          (greedy-color-in-order adj ordered))))))

;; =============================================================================
;; Smallest-Degree-Last (SDL) Coloring (Matula & Beck)
;; =============================================================================

(defn- sdl-peeling-order
  "Returns vertices in Smallest-Degree-Last peeling order (lowest-degree first)
   in O(V + E) using degree buckets."
  [adj]
  (let [nodes   (keys adj)
        degs0   (reduce-kv (fn [m u ns] (assoc m u (count ns))) {} adj)
        buckets0 (reduce-kv (fn [bm u d] (update bm d (fnil conj #{}) u)) {} degs0)
        max-d   (reduce max 0 (vals degs0))]
    (loop [buckets buckets0
           degs    degs0
           rem-set (set nodes)
           min-d   0
           peeled  []]
      (if (empty? rem-set)
        peeled
        (let [[d bset] (loop [cd min-d]
                         (let [bs (get buckets cd)]
                           (if (seq bs)
                             [cd bs]
                             (if (< cd max-d)
                               (recur (inc cd))
                               [cd nil]))))
              v        (first bset)
              buckets1 (assoc buckets d (disj bset v))
              rem1     (disj rem-set v)
              [degs' buckets' min-d']
              (reduce (fn [[dm bm md] u]
                        (if (contains? rem1 u)
                          (let [od (get dm u)
                                nd (dec od)]
                            [(assoc dm u nd)
                             (-> bm
                                 (update od disj u)
                                 (update nd (fnil conj #{}) u))
                             (min md nd)])
                          [dm bm md]))
                      [degs buckets1 d]
                      (get adj v))]
          (recur buckets' degs' rem1 min-d' (conj peeled v)))))))

(defn coloring-sdl
  "Computes a proper vertex coloring using the Smallest-Degree-Last (SDL)
   ordering (Matula & Beck): iteratively removes a minimum-degree vertex, then
   greedily colors vertices in reverse removal order. Guarantees at most
   `degeneracy(g) + 1` colors.

   Returns `{:chromatic-number k :colors {node color ...}}`, or `nil` if `g`
   contains a self-loop.
   Time complexity: O(V + E)."
  [g]
  (let [[adj loop?] (symmetric-adj g)]
    (when-not loop?
      (if (empty? adj)
        {:chromatic-number 0 :colors {}}
        (greedy-color-in-order adj (rseq (sdl-peeling-order adj)))))))

;; =============================================================================
;; Exact Chordal Graph Coloring
;; =============================================================================

(defn chordal-coloring
  "Computes an exact minimum vertex coloring of undirected chordal graph `g`
   in linear time by greedily coloring vertices in reverse Perfect Elimination
   Ordering (PEO).

   Returns `{:chromatic-number k :colors {node color ...}}`, or `nil` if `g`
   is directed, not chordal, or contains a self-loop.
   Time complexity: O(V + E)."
  [g]
  (when-let [peo (structure/perfect-elimination-ordering g)]
    (let [[adj loop?] (symmetric-adj g)]
      (when-not loop?
        (if (empty? peo)
          {:chromatic-number 0 :colors {}}
          (greedy-color-in-order adj (rseq peo)))))))

;; =============================================================================
;; DSatur (Degree of Saturation)
;; =============================================================================

(defn coloring-dsatur
  "Computes a proper vertex coloring using the DSatur heuristic (at each step,
   colors the uncolored vertex with highest saturation degree, breaking ties by
   degree).

   Returns `{:chromatic-number k :colors {node color ...}}`, or `nil` if `g`
   contains a self-loop.
   Time complexity: O(V^2)."
  [g]
  (let [[adj loop?] (symmetric-adj g)]
    (when-not loop?
      (if (empty? adj)
        {:chromatic-number 0 :colors {}}
        (let [nodes (keys adj)
              degs  (reduce-kv (fn [m u ns] (assoc m u (count ns))) {} adj)]
          (loop [uncolored (set nodes)
                 forbidden (zipmap nodes (repeat #{}))
                 colors    {}
                 max-c     0]
            (if (empty? uncolored)
              {:chromatic-number max-c :colors colors}
              (let [u (first
                       (reduce (fn [[bu bs bd :as best] v]
                                 (let [sv (count (get forbidden v))
                                       dv (get degs v)]
                                   (if (or (nil? bu)
                                           (> sv bs)
                                           (and (= sv bs) (> dv bd)))
                                     [v sv dv]
                                     best)))
                               [nil -1 -1]
                               uncolored))
                    c          (smallest-available-color (get forbidden u))
                    uncolored' (disj uncolored u)
                    colors'    (assoc colors u c)
                    forbidden' (reduce (fn [fm nb]
                                         (if (contains? uncolored' nb)
                                           (update fm nb conj c)
                                           fm))
                                       forbidden
                                       (get adj u))]
                (recur uncolored' forbidden' colors' (max max-c c))))))))))

;; =============================================================================
;; Exact Coloring (Branch-and-Bound Backtracking)
;; =============================================================================

(defn- exact-dfs
  [ordered idx adj colors max-used state]
  (cond
    (:timed-out? state)
    state

    (> (now-ms) (:deadline state))
    (assoc state :timed-out? true)

    (>= idx (count ordered))
    (if (< max-used (:best-k state))
      (assoc state :best-k max-used :best-colors colors)
      state)

    :else
    (let [u         (nth ordered idx)
          forbidden (reduce (fn [s v]
                              (if-let [cv (get colors v)] (conj s cv) s))
                            #{}
                            (get adj u))
          ;; Try existing colors 1..max-used
          state1    (loop [c  1
                           st state]
                      (cond
                        (or (> c max-used) (:timed-out? st) (>= max-used (:best-k st)))
                        st

                        (contains? forbidden c)
                        (recur (inc c) st)

                        :else
                        (recur (inc c)
                               (exact-dfs ordered (inc idx) adj (assoc colors u c) max-used st))))
          ;; Try introducing one new color (symmetry breaking) if strictly < best-k
          new-c     (inc max-used)]
      (if (and (not (:timed-out? state1))
               (< new-c (:best-k state1)))
        (exact-dfs ordered (inc idx) adj (assoc colors u new-c) new-c state1)
        state1))))

(defn coloring-exact
  "Computes an exact optimal vertex coloring (minimum chromatic number) via
   branch-and-bound backtracking seeded with DSatur's upper bound.

   `opts` (optional map):
   - `:timeout-ms` — time budget in milliseconds (default `5000`)

   Returns `{:chromatic-number k :colors {node color ...} :timed-out? bool}`,
   or `nil` if `g` contains a self-loop."
  ([g]
   (coloring-exact g {}))
  ([g opts]
   (let [[adj loop?] (symmetric-adj g)]
     (when-not loop?
       (if (empty? adj)
         {:chromatic-number 0 :colors {} :timed-out? false}
         (let [dsatur     (coloring-dsatur g)
               upper-k    (:chromatic-number dsatur)
               has-edges? (boolean (some seq (vals adj)))]
           ;; Fast-path: 1 color (edgeless) or 2 colors (bipartite with edges) is already optimal!
           (if (or (<= upper-k 1) (and has-edges? (= upper-k 2)))
             (assoc dsatur :timed-out? false)
             (let [ordered    (vec (sort-by (fn [u] (- (count (get adj u)))) (keys adj)))
                   timeout-ms (get opts :timeout-ms 5000)
                   init-state {:best-k      upper-k
                               :best-colors (:colors dsatur)
                               :deadline    (+ (now-ms) timeout-ms)
                               :timed-out?  false}
                   final      (exact-dfs ordered 0 adj {} 0 init-state)]
               {:chromatic-number (:best-k final)
                :colors           (:best-colors final)
                :timed-out?       (:timed-out? final)}))))))))
