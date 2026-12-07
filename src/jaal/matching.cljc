(ns jaal.matching
  "Graph matching algorithms:
   - `hopcroft-karp`: Maximum cardinality bipartite matching (O(E * sqrt(V)))
   - `hungarian`: Minimum / maximum weight bipartite matching (O(V^3))
   - `blossom`: Edmonds' Blossom algorithm for general undirected graphs (O(V^3))
   - `gale-shapley`: Stable marriage matching (O(V^2))"
  (:require [jaal.internal.queue :as q]
            [jaal.model :as model]))

(defn- ensure-undirected!
  [g fn-name]
  (when-not (model/undirected? g)
    (throw (ex-info (str fn-name " expects an undirected graph")
                    {:kind (:kind g)}))))

;; =============================================================================
;; Internal Bipartite 2-Coloring Partition
;; =============================================================================

(defn- bipartite-partition
  "2-colors undirected graph `g` via BFS. Returns `{:left [...] :right [...]}`
   if bipartite, or `nil` if an odd cycle (including self-loop) exists."
  [g]
  (let [out (:out-edges g)]
    (loop [remaining (keys (:nodes g))
           colors    {}]
      (if-let [start (first remaining)]
        (if (contains? colors start)
          (recur (rest remaining) colors)
          (when-let [colored
                     (loop [frontier (q/enqueue q/empty-queue start)
                            cols     (assoc colors start 0)]
                       (if-let [[u rest-q] (q/dequeue frontier)]
                         (let [cu  (get cols u)
                               ncu (- 1 cu)
                               [q' c' ok?]
                               (reduce (fn [[qa ca ok] v]
                                         (if-not ok
                                           (reduced [qa ca false])
                                           (if (contains? ca v)
                                             (if (= (get ca v) cu)
                                               (reduced [qa ca false])
                                               [qa ca true])
                                             [(q/enqueue qa v) (assoc ca v ncu) true])))
                                       [rest-q cols true]
                                       (keys (get out u)))]
                           (when ok?
                             (recur q' c')))
                         cols))]
            (recur (rest remaining) colored)))
        (let [left  (vec (keep (fn [[u c]] (when (zero? c) u)) colors))
              right (vec (keep (fn [[u c]] (when (= 1 c) u)) colors))]
          {:left left :right right})))))

(defn- matching-map->result
  [pair-u-v]
  (let [matching (reduce (fn [m [u v]] (assoc m u v v u)) {} pair-u-v)]
    {:matching matching
     :pairs    (vec pair-u-v)
     :size     (count pair-u-v)}))

;; =============================================================================
;; Hopcroft-Karp: O(E * sqrt(V)) Maximum Bipartite Matching
;; =============================================================================

(defn- hk-bfs
  [out left pair-u pair-v]
  (let [[q0 d0] (reduce (fn [[qa da] u]
                          (if (contains? pair-u u)
                            [qa (assoc da u ::inf)]
                            [(q/enqueue qa u) (assoc da u 0)]))
                        [q/empty-queue {}]
                        left)]
    (loop [frontier q0
           dist     d0
           found?   false]
      (if-let [[u rest-q] (q/dequeue frontier)]
        (let [du         (get dist u)
              [q' d' f'] (reduce (fn [[qa da fn?] v]
                                   (if-let [pv (get pair-v v)]
                                     (if (= ::inf (get da pv ::inf))
                                       [(q/enqueue qa pv) (assoc da pv (inc du)) fn?]
                                       [qa da fn?])
                                     [qa da true]))
                                 [rest-q dist found?]
                                 (keys (get out u)))]
          (recur q' d' f'))
        [found? dist]))))

(defn- hk-dfs
  [out u pair-u pair-v dist]
  (let [du (get dist u)]
    (loop [nbrs (seq (keys (get out u)))
           pu   pair-u
           pv   pair-v
           d    dist]
      (if-let [v (first nbrs)]
        (let [matched-u (get pv v ::free)]
          (cond
            (= ::free matched-u)
            [true (assoc pu u v) (assoc pv v u) d]

            (= (get d matched-u) (inc du))
            (let [[ok? pu' pv' d'] (hk-dfs out matched-u pu pv d)]
              (if ok?
                [true (assoc pu' u v) (assoc pv' v u) d']
                (recur (next nbrs) pu' pv' d')))

            :else
            (recur (next nbrs) pu pv d)))
        [false pu pv (assoc d u ::inf)]))))

(defn hopcroft-karp
  "Finds a maximum-cardinality matching in an undirected bipartite graph `g`
   using the Hopcroft-Karp algorithm.

   Returns `{:matching {u v, v u, ...}, :pairs [[u v] ...], :size k}`, or
   `nil` if `g` is not bipartite. Throws if `g` is directed.

   Time complexity: O(E * sqrt(V)). Space complexity: O(V)."
  [g]
  (ensure-undirected! g "hopcroft-karp")
  (when-let [{:keys [left]} (bipartite-partition g)]
    (let [out (:out-edges g)]
      (loop [pair-u {}
             pair-v {}]
        (let [[found? dist] (hk-bfs out left pair-u pair-v)]
          (if-not found?
            (matching-map->result (vec pair-u))
            (let [[pu' pv' _]
                  (reduce (fn [[pu pv d] u]
                            (if (contains? pu u)
                              [pu pv d]
                              (let [[_ pu1 pv1 d1] (hk-dfs out u pu pv d)]
                                [pu1 pv1 d1])))
                          [pair-u pair-v dist]
                          left)]
              (recur pu' pv'))))))))

;; =============================================================================
;; Hungarian (Kuhn-Munkres): O(V^3) Weighted Bipartite Matching
;; =============================================================================

(defn hungarian
  "Finds an optimal weighted matching (maximum cardinality of minimum or maximum
   total weight) in an undirected weighted bipartite graph `g` using the
   Hungarian (Kuhn-Munkres) algorithm.

   `opts` (optional map):
   - `:mode` — `:min` (default) or `:max`

   Returns `{:matching {u v, ...}, :pairs [[u v] ...], :size k, :total-weight w}`,
   or `nil` if `g` is not bipartite. Throws if `g` is directed.

   Time complexity: O(V^3). Space complexity: O(V^2)."
  ([g]
   (hungarian g {}))
  ([g opts]
   (ensure-undirected! g "hungarian")
   (let [mode (get opts :mode :min)]
     (when-not (contains? #{:min :max} mode)
       (throw (ex-info (str "Expected :mode :min or :max, got: " (pr-str mode))
                       {:mode mode})))
     (when-let [{:keys [left right]} (bipartite-partition g)]
       (let [m (count left)
             k (count right)
             n (max m k)]
         (if (zero? n)
           {:matching {} :pairs [] :size 0 :total-weight 0}
           (let [sign    (if (= mode :max) -1 1)
                 max-abs (reduce-kv (fn [mx _ nbrs]
                                      (reduce (fn [m2 w] (max m2 (abs w))) mx (vals nbrs)))
                                    1
                                    (:out-edges g))
                 ;; Big-M penalty for missing real edges so real edges are always preferred
                 big-m   (* (inc n) (inc (* 2 max-abs)))
                 cost-fn (fn [i j]
                           ;; 1-indexed i, j in 1..n
                           (if (or (> i m) (> j k))
                             0
                             (let [lu (nth left (dec i))
                                   rv (nth right (dec j))
                                   w  (model/edge-data g lu rv ::missing)]
                               (if (= ::missing w)
                                 big-m
                                 (* sign w)))))
                 zeros   (vec (repeat (inc n) 0))
                 [_ _ p-final]
                 (reduce
                  (fn [[u v p] i]
                    (let [p0 (assoc p 0 i)]
                      (loop [j0   0
                             u    u
                             v    v
                             p    p0
                             minv (vec (repeat (inc n) ::inf))
                             used (vec (repeat (inc n) false))
                             way  zeros]
                        (let [used' (assoc used j0 true)
                              i0    (nth p j0)
                              [delta j1 minv' way']
                              (loop [j    1
                                     del  ::inf
                                     best 0
                                     mv   minv
                                     wy   way]
                                (if (> j n)
                                  [del best mv wy]
                                  (if (nth used' j)
                                    (recur (inc j) del best mv wy)
                                    (let [cur (- (cost-fn i0 j) (nth u i0) (nth v j))
                                          [mv1 wy1] (let [mj (nth mv j)]
                                                      (if (or (= ::inf mj) (< cur mj))
                                                        [(assoc mv j cur) (assoc wy j j0)]
                                                        [mv wy]))
                                          mj1 (nth mv1 j)
                                          [del1 best1] (if (or (= ::inf del) (< mj1 del))
                                                         [mj1 j]
                                                         [del best])]
                                      (recur (inc j) del1 best1 mv1 wy1)))))
                              [u' v' minv'']
                              (loop [j  0
                                     ua u
                                     va v
                                     mv minv']
                                (if (> j n)
                                  [ua va mv]
                                  (if (nth used' j)
                                    (recur (inc j)
                                           (update ua (nth p j) + delta)
                                           (update va j - delta)
                                           mv)
                                    (recur (inc j)
                                           ua
                                           va
                                           (update mv j - delta)))))]
                          (if (zero? (nth p j1))
                            ;; Augment along `way'`
                            (let [p' (loop [j j1
                                            pa p]
                                       (if (zero? j)
                                         pa
                                         (let [prev (nth way' j)]
                                           (recur prev (assoc pa j (nth pa prev))))))]
                              [u' v' p'])
                            (recur j1 u' v' p minv'' used' way'))))))
                  [zeros zeros zeros]
                  (range 1 (inc n)))
                 real-pairs (vec (for [j (range 1 (inc k))
                                       :let [i (nth p-final j)]
                                       :when (and (pos? i) (<= i m))
                                       :let [lu (nth left (dec i))
                                             rv (nth right (dec j))]
                                       :when (model/has-edge? g lu rv)]
                                   [lu rv]))
                 total-w    (reduce (fn [acc [u v]] (+ acc (model/edge-data g u v)))
                                    0
                                    real-pairs)]
             (assoc (matching-map->result real-pairs)
                    :total-weight total-w))))))))

;; =============================================================================
;; Edmonds' Blossom Algorithm: O(V^3) General Undirected Maximum Matching
;; =============================================================================

(defn- blossom-lca
  [a b base match-map parent]
  (let [anc-a (loop [x   (get base a a)
                     acc #{}]
                (let [acc' (conj acc x)
                      mx   (get match-map x ::free)]
                  (if (= ::free mx)
                    acc'
                    (recur (get base (get parent mx) (get parent mx)) acc'))))]
    (loop [y (get base b b)]
      (if (contains? anc-a y)
        y
        (let [my (get match-map y ::free)]
          (recur (get base (get parent my) (get parent my))))))))

(defn- mark-blossom-path
  [v b children base match-map parent]
  (loop [curr   v
         ch     children
         bloss  #{}
         par    parent]
    (let [bc (get base curr curr)]
      (if (= bc b)
        [bloss par]
        (let [mc     (get match-map curr)
              bloss' (conj bloss bc (get base mc mc))
              par'   (assoc par curr ch)]
          (recur (get par' mc) mc bloss' par'))))))

(defn- find-augmenting-blossom
  [out nodes root match-map]
  (let [init-base (zipmap nodes nodes)]
    (loop [frontier (q/enqueue q/empty-queue root)
           used     #{root}
           parent   {}
           base     init-base]
      (when-let [[v rest-q] (q/dequeue frontier)]
        (let [step
              (reduce
               (fn [[qa us par bs] to]
                 (let [bv  (get bs v v)
                       bto (get bs to to)]
                   (cond
                     (or (= to v) (= bv bto) (= (get match-map v ::free) to))
                     [qa us par bs]

                     (or (= to root)
                         (and (contains? match-map to)
                              (contains? par (get match-map to))))
                     ;; Blossom detected: contract into cur-base
                     (let [cur-base  (blossom-lca v to bs match-map par)
                           [b1 par1] (mark-blossom-path v cur-base to bs match-map par)
                           [b2 par2] (mark-blossom-path to cur-base v bs match-map par1)
                           b-set     (into b1 b2)
                           [qa' us' bs']
                           (reduce (fn [[q1 u1 bmap] x]
                                     (if (contains? b-set (get bmap x x))
                                       (let [bmap' (assoc bmap x cur-base)]
                                         (if (contains? u1 x)
                                           [q1 u1 bmap']
                                           [(q/enqueue q1 x) (conj u1 x) bmap']))
                                       [q1 u1 bmap]))
                                   [qa us bs]
                                   nodes)]
                       [qa' us' par2 bs'])

                     (not (contains? par to))
                     (let [par' (assoc par to v)]
                       (if-not (contains? match-map to)
                         (reduced [:found to par'])
                         (let [m (get match-map to)]
                           [(q/enqueue qa m) (conj us m) par' bs])))

                     :else
                     [qa us par bs])))
               [rest-q used parent base]
               (keys (get out v)))]
          (if (= :found (first step))
            [(second step) (nth step 2)]
            (let [[q' u' p' b'] step]
              (recur q' u' p' b'))))))))

(defn- augment-blossom
  [match-map end-v parent]
  (loop [v end-v
         m match-map]
    (if (nil? v)
      m
      (let [pv  (get parent v)
            ppv (get m pv)]
        (recur ppv (-> m (assoc v pv) (assoc pv v)))))))

(defn blossom
  "Finds a maximum-cardinality matching in any general (possibly non-bipartite)
   undirected graph `g` using Edmonds' Blossom algorithm.

   Returns `{:matching {u v, v u, ...}, :pairs [[u v] ...], :size k}`.
   Throws if `g` is directed.

   Time complexity: O(V^3). Space complexity: O(V)."
  [g]
  (ensure-undirected! g "blossom")
  (let [nodes (vec (keys (:nodes g)))
        out   (:out-edges g)
        final-match
        (reduce (fn [m root]
                  (if (contains? m root)
                    m
                    (if-let [[end-v parent] (find-augmenting-blossom out nodes root m)]
                      (augment-blossom m end-v parent)
                      m)))
                {}
                nodes)
        pairs (loop [entries (seq final-match)
                     seen    #{}
                     acc     []]
                (if-let [[u v] (first entries)]
                  (let [k (hash-set u v)]
                    (if (contains? seen k)
                      (recur (rest entries) seen acc)
                      (recur (rest entries) (conj seen k) (conj acc [u v]))))
                  acc))]
    {:matching final-match
     :pairs    pairs
     :size     (count pairs)}))

;; =============================================================================
;; Gale-Shapley: O(V^2) Stable Marriage
;; =============================================================================

(defn gale-shapley
  "Computes a proposer-optimal stable matching using the Gale-Shapley algorithm.

   - `left-prefs`: map `{proposer [pref-1 pref-2 ...]}`
   - `right-prefs`: map `{receiver [pref-1 pref-2 ...]}`

   Returns `{:matches {left right ...}, :reverse {right left ...}}`.

   Time complexity: O(V^2). Space complexity: O(V^2)."
  [left-prefs right-prefs]
  (let [right-ranks (reduce-kv (fn [m r prefs]
                                 (assoc m r (zipmap prefs (range))))
                               {}
                               right-prefs)
        init-q      (q/queue (keys left-prefs))
        init-next   (reduce-kv (fn [m l prefs] (assoc m l (seq prefs))) {} left-prefs)]
    (loop [free-q  init-q
           next-p  init-next
           l->r    {}
           r->l    {}]
      (if-let [[l rest-q] (q/dequeue free-q)]
        (if-let [r (first (get next-p l))]
          (let [next-p' (update next-p l next)
                ranks   (get right-ranks r {})]
            (if-not (contains? ranks l)
              ;; Receiver does not rank l at all; l tries next preference
              (recur (q/enqueue rest-q l) next-p' l->r r->l)
              (if-let [cur-l (get r->l r)]
                (if (< (get ranks l) (get ranks cur-l))
                  ;; Receiver prefers new proposer l over cur-l
                  (recur (q/enqueue rest-q cur-l)
                         next-p'
                         (-> l->r (dissoc cur-l) (assoc l r))
                         (assoc r->l r l))
                  ;; Receiver rejects l
                  (recur (q/enqueue rest-q l) next-p' l->r r->l))
                ;; Receiver is free
                (recur rest-q
                       next-p'
                       (assoc l->r l r)
                       (assoc r->l r l)))))
          ;; Exhausted l's preference list
          (recur rest-q next-p l->r r->l))
        {:matches l->r
         :reverse r->l}))))
