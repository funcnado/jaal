(ns jaal.property.structure
  "Structural graph predicates and chordality recognition:
   `tree?`, `forest?`, `arborescence?`, `arborescence-root`, `branching?`,
   `complete?`, `regular?`, `minimum-degree`, `connected?`,
   `strongly-connected?`, `weakly-connected?`, `chordal?`, and
   `perfect-elimination-ordering`."
  (:require [jaal.connectivity :as conn]
            [jaal.model :as model]
            [jaal.property.cyclicity :as cyc]
            [jaal.traversal :as traversal]))

;; =============================================================================
;; Connectivity Predicates
;; =============================================================================

(defn strongly-connected?
  "Returns `true` if `g` is strongly connected (for undirected graphs, equivalent
   to `connected?`; empty graphs return `true`)."
  [g]
  (if (model/undirected? g)
    (<= (count (conn/connected-components g)) 1)
    (<= (count (conn/strongly-connected-components g)) 1)))

(defn weakly-connected?
  "Returns `true` if `g` is weakly connected (empty graphs return `true`)."
  [g]
  (if (model/undirected? g)
    (<= (count (conn/connected-components g)) 1)
    (<= (count (conn/weakly-connected-components g)) 1)))

(defn connected?
  "Returns `true` if `g` is connected (undirected) or strongly connected
   (directed). Empty graphs return `true`."
  [g]
  (strongly-connected? g))

;; =============================================================================
;; Tree, Forest, Arborescence & Branching Predicates
;; =============================================================================

(defn tree?
  "Returns `true` if `g` is an undirected tree (non-empty, connected, acyclic)."
  [g]
  (and (model/undirected? g)
       (let [n (model/order g)]
         (and (pos? n)
              (= (model/edge-count g) (dec n))
              (connected? g)
              (cyc/acyclic? g)))))

(defn forest?
  "Returns `true` if `g` is an undirected forest (loopless and acyclic).
   An empty undirected graph is a forest."
  [g]
  (and (model/undirected? g)
       (cyc/acyclic? g)))

(defn arborescence-root
  "Returns the unique root node of directed arborescence `g`, or `nil` if `g`
   is not an arborescence."
  [g]
  (when (model/directed? g)
    (let [n (model/order g)]
      (when (and (pos? n) (= (model/edge-count g) (dec n)))
        (let [[roots ok?]
              (reduce (fn [[rs ok] u]
                        (if-not ok
                          (reduced [rs false])
                          (let [ind (model/in-degree g u)]
                            (cond
                              (zero? ind) [(conj rs u) (<= (count rs) 0)]
                              (= 1 ind)   [rs true]
                              :else       (reduced [rs false])))))
                      [[] true]
                      (keys (:nodes g)))]
          (when (and ok? (= 1 (count roots)))
            (let [root (first roots)]
              (when (= n (count (traversal/bfs g root)))
                root))))))))

(defn arborescence?
  "Returns `true` if `g` is a directed arborescence (a rooted directed tree
   where every node is reachable from a unique root with in-degree 0)."
  [g]
  (some? (arborescence-root g)))

(defn branching?
  "Returns `true` if `g` is a directed forest (every vertex has in-degree <= 1
   and `g` is acyclic)."
  [g]
  (and (model/directed? g)
       (every? #(<= (model/in-degree g %) 1) (keys (:nodes g)))
       (cyc/acyclic? g)))

;; =============================================================================
;; Complete, Regular & Degree Queries
;; =============================================================================

(defn- no-self-loops?
  [g]
  (every? (fn [[u nbrs]] (not (contains? nbrs u))) (:out-edges g)))

(defn complete?
  "Returns `true` if `g` is a simple complete graph (every pair of distinct
   vertices is connected, with no self-loops)."
  [g]
  (let [n (model/order g)]
    (if (<= n 1)
      (no-self-loops? g)
      (let [expected (if (model/undirected? g)
                       (quot (* n (dec n)) 2)
                       (* n (dec n)))]
        (and (= (model/edge-count g) expected)
             (no-self-loops? g))))))

(defn regular?
  "Returns `true` if `g` is `k`-regular:
   - Undirected: every vertex has degree `k` (self-loops count as 2).
   - Directed: every vertex has `in-degree == k` and `out-degree == k`."
  [g k]
  (let [nodes (keys (:nodes g))]
    (if (empty? nodes)
      true
      (if (model/undirected? g)
        (every? (fn [u]
                  (let [nbrs (get-in g [:out-edges u])]
                    (= k (+ (count nbrs) (if (contains? nbrs u) 1 0)))))
                nodes)
        (every? (fn [u]
                  (and (= k (model/out-degree g u))
                       (= k (model/in-degree g u))))
                nodes)))))

(defn minimum-degree
  "Returns the minimum vertex degree in `g` (0 for an empty graph).
   For directed graphs, uses total degree `in-degree + out-degree`."
  [g]
  (let [nodes (keys (:nodes g))]
    (if (empty? nodes)
      0
      (if (model/undirected? g)
        (reduce min (map (fn [u]
                           (let [nbrs (get-in g [:out-edges u])]
                             (+ (count nbrs) (if (contains? nbrs u) 1 0))))
                         nodes))
        (reduce min (map (fn [u] (+ (model/in-degree g u) (model/out-degree g u)))
                         nodes))))))

;; =============================================================================
;; Chordality (Maximum Cardinality Search & PEO Verification)
;; =============================================================================

(defn- mcs-ordering
  "Maximum Cardinality Search (Tarjan & Yannakakis) in O(V + E) using bucket sets."
  [g]
  (let [nodes (vec (keys (:nodes g)))]
    (if (empty? nodes)
      []
      (loop [buckets {0 (set nodes)}
             weights (zipmap nodes (repeat 0))
             rem-set (set nodes)
             max-w   0
             order   []]
        (if (empty? rem-set)
          order
          ;; Find highest non-empty bucket
          (let [[w bset] (loop [cw max-w]
                           (let [bs (get buckets cw)]
                             (if (seq bs)
                               [cw bs]
                               (recur (dec cw)))))
                v        (first bset)
                buckets1 (assoc buckets w (disj bset v))
                rem1     (disj rem-set v)
                [w' b' mw']
                (reduce (fn [[wm bm mw] u]
                          (if (and (not= u v) (contains? rem1 u))
                            (let [ow (get wm u)
                                  nw (inc ow)]
                              [(assoc wm u nw)
                               (-> bm
                                   (update ow disj u)
                                   (update nw (fnil conj #{}) u))
                               (max mw nw)])
                            [wm bm mw]))
                        [weights buckets1 w]
                        (keys (get-in g [:out-edges v])))]
            (recur b' w' rem1 mw' (conj order v))))))))

(defn- valid-peo?
  "Verifies whether the reverse of `mcs-order` is a Perfect Elimination Ordering:
   for every vertex `v`, its earlier neighbors in `mcs-order` form a clique."
  [g mcs-order]
  (let [pos (zipmap mcs-order (range))]
    (every? (fn [v]
              (let [pv      (get pos v)
                    earlier (filterv (fn [u] (and (not= u v) (< (get pos u) pv)))
                                     (keys (get-in g [:out-edges v])))
                    k       (count earlier)]
                ;; Linear-time check: if `u-last` is the latest earlier neighbor,
                ;; checking all pairs in `earlier` is exact (or checking u-last's
                ;; neighbors contain all other earlier neighbors - Tarjan/Yannakakis).
                (if (< k 2)
                  true
                  (let [u-last   (reduce (fn [a b] (if (> (get pos a) (get pos b)) a b)) earlier)
                        u-nbrs   (get-in g [:out-edges u-last])]
                    (every? (fn [u] (or (= u u-last) (contains? u-nbrs u))) earlier)))))
            mcs-order)))

(defn perfect-elimination-ordering
  "Returns a Perfect Elimination Ordering (PEO) vector for undirected chordal
   graph `g` (each vertex's later neighbors in the returned order form a clique),
   or `nil` if `g` is directed or not chordal.

   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (when (model/undirected? g)
    (let [mcs (mcs-ordering g)]
      (when (valid-peo? g mcs)
        (vec (rseq mcs))))))

(defn chordal?
  "Returns `true` if `g` is an undirected chordal (triangulated) graph — every
   cycle of length >= 4 has a chord.

   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (some? (perfect-elimination-ordering g)))

(defn chordal-max-clique
  "Finds an exact maximum clique of undirected chordal graph `g` in linear time
   using its Perfect Elimination Ordering (PEO): for each vertex `v`, `{v}` union
   its later neighbors in the PEO forms a clique, and the largest such clique is
   globally maximum.

   Returns a set `#{...}`, or `nil` if `g` is directed or not chordal.
   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (when-let [peo (perfect-elimination-ordering g)]
    (if (empty? peo)
      #{}
      (let [pos       (zipmap peo (range))
            out-edges (:out-edges g)]
        (reduce (fn [best v]
                  (let [pv     (get pos v)
                        clique (reduce (fn [s u]
                                         (if (> (get pos u) pv) (conj s u) s))
                                       #{v}
                                       (keys (get out-edges v)))]
                    (if (> (count clique) (count best)) clique best)))
                #{}
                peo)))))

(defn chordal-max-independent-set
  "Finds an exact maximum independent set of undirected chordal graph `g` in
   linear time via a greedy forward pass over its Perfect Elimination Ordering
   (PEO).

   Returns a set `#{...}`, or `nil` if `g` is directed or not chordal.
   Time complexity: O(V + E). Space complexity: O(V + E)."
  [g]
  (when-let [peo (perfect-elimination-ordering g)]
    (let [out-edges (:out-edges g)]
      (first
       (reduce (fn [[indep blocked] v]
                 (if (contains? blocked v)
                   [indep blocked]
                   [(conj indep v)
                    (into (conj blocked v) (keys (get out-edges v)))]))
               [#{} #{}]
               peo)))))
