(ns jaal.dag.algorithm
  "Algorithms specialized for Directed Acyclic Graphs (`DAG`), leveraging
   guaranteed acyclicity for O(V + E) total functions:
   - `topological-sort` & `topological-generations`
   - `longest-path` (global critical path & pairwise)
   - `shortest-path` & `single-source-distances` (supports negative weights)
   - `sources`, `sinks`, `ancestors`, `descendants`, `path-count`,
     and `lowest-common-ancestors`"
  (:refer-clojure :exclude [ancestors descendants])
  (:require [clojure.set :as set]
            [jaal.internal.queue :as q]
            [jaal.model :as model]
            [jaal.traversal.sort :as tsort]))

(defn- unwrap
  [dag]
  (:graph dag))

;; =============================================================================
;; Topological Ordering & Generations
;; =============================================================================

(defn topological-sort
  "Returns a topological ordering vector of all nodes in `dag`.
   Total function: O(V + E)."
  [dag]
  (let [g (unwrap dag)]
    (or (tsort/topological-sort g)
        (throw (ex-info "DAG invariant violated: graph contains a cycle" {})))))

(defn topological-generations
  "Partitions `dag` into topological generations (vector of vectors).
   Each generation contains nodes with the same longest hop-distance from
   sources — nodes within the same generation have no dependencies on each other
   and can be processed in parallel.

   Time complexity: O(V + E)."
  [dag]
  (let [g      (unwrap dag)
        nodes  (keys (:nodes g))
        [in-deg zeros]
        (reduce (fn [[dm zs] u]
                  (let [d (model/in-degree g u)]
                    [(assoc dm u d) (if (zero? d) (conj zs u) zs)]))
                [{} []]
                nodes)]
    (loop [deg  in-deg
           cur  zeros
           gens []]
      (if (empty? cur)
        gens
        (let [[deg' nxt]
              (reduce (fn [[dm nq] u]
                        (reduce (fn [[d2 q2] v]
                                  (let [nd (dec (get d2 v))]
                                    [(assoc d2 v nd)
                                     (if (zero? nd) (conj q2 v) q2)]))
                                [dm nq]
                                (keys (get-in g [:out-edges u]))))
                      [deg []]
                      cur)]
          (recur deg' nxt (conj gens cur)))))))

;; =============================================================================
;; Path Reconstruction & DP Helpers
;; =============================================================================

(defn- reconstruct-path
  [end start preds]
  (loop [curr end
         acc  ()]
    (let [acc' (conj acc curr)]
      (if (= curr start)
        (vec acc')
        (if-let [p (get preds curr)]
          (recur p acc')
          (vec acc'))))))

(defn- dag-dp
  "Single-source DP over topological slice `rel-nodes` starting from `from`.
   `better?` is `(fn [cand cur])` returning true when `cand` improves on `cur`."
  [g rel-nodes from zero add better?]
  (reduce (fn [[dists _preds :as st] u]
            (let [du (get dists u ::none)]
              (if (= ::none du)
                st
                (reduce-kv (fn [[ds ps] v w]
                             (let [cand (add du w)
                                   cur  (get ds v ::none)]
                               (if (or (= ::none cur) (better? cand cur))
                                 [(assoc ds v cand) (assoc ps v u)]
                                 [ds ps])))
                           st
                           (get-in g [:out-edges u])))))
          [{from zero} {}]
          rel-nodes))

;; =============================================================================
;; Longest (Critical) Path, Shortest Path & Single-Source Distances
;; =============================================================================

(defn longest-path
  "Finds a maximum-weight path in weighted `dag` in O(V + E) time.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).

   - 1/2-arity `(longest-path dag)` / `(longest-path dag opts)`: finds the global
     critical path across all nodes. Returns `{:nodes [...] :weight w}`
     (`{:nodes [] :weight zero}` if empty).
   - 3/4-arity `(longest-path dag from to)` / `(longest-path dag from to opts)`:
     finds the longest path from `from` to `to`. Returns `{:nodes [...] :weight w}`
     or `nil` if unreachable."
  ([dag]
   (longest-path dag {}))
  ([dag opts]
   (let [g      (unwrap dag)
         zero   (get opts :zero 0)
         add    (get opts :add +)
         cmp    (get opts :compare compare)
         sorted (topological-sort dag)]
     (if (empty? sorted)
       {:nodes [] :weight zero}
       (let [[dists preds]
             (reduce (fn [[ds ps] u]
                       (let [du (get ds u zero)]
                         (reduce-kv (fn [[d2 p2] v w]
                                      (let [cand (add du w)
                                            cur  (get d2 v ::none)]
                                        (if (or (= ::none cur) (pos? (cmp cand cur)))
                                          [(assoc d2 v cand) (assoc p2 v u)]
                                          [d2 p2])))
                                    [(assoc ds u du) ps]
                                    (get-in g [:out-edges u]))))
                     [{} {}]
                     sorted)
             [best-u best-w]
             (reduce-kv (fn [[bu bw :as best] u d]
                          (if (or (= ::none bu) (pos? (cmp d bw))) [u d] best))
                        [::none ::none]
                        dists)]
         {:nodes  (reconstruct-path best-u ::none preds)
          :weight best-w}))))
  ([dag from to]
   (longest-path dag from to {}))
  ([dag from to opts]
   (let [g (unwrap dag)]
     (when (and (model/has-node? g from) (model/has-node? g to))
       (let [zero   (get opts :zero 0)
             add    (get opts :add +)
             cmp    (get opts :compare compare)
             sorted (topological-sort dag)
             rel    (drop-while #(not= % from) sorted)]
         (when (seq rel)
           (let [[dists preds] (dag-dp g rel from zero add #(pos? (cmp %1 %2)))]
             (when (contains? dists to)
               {:nodes  (reconstruct-path to from preds)
                :weight (get dists to)}))))))))

(defn shortest-path
  "Finds the minimum-weight path from `from` to `to` in weighted `dag`
   (supports negative edge weights and custom weight algebras) in O(V + E) time.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:nodes [...] :weight w}` or `nil` if unreachable."
  ([dag from to]
   (shortest-path dag from to {}))
  ([dag from to opts]
   (let [g (unwrap dag)]
     (when (and (model/has-node? g from) (model/has-node? g to))
       (let [zero   (get opts :zero 0)
             add    (get opts :add +)
             cmp    (get opts :compare compare)
             sorted (topological-sort dag)
             rel    (drop-while #(not= % from) sorted)]
         (when (seq rel)
           (let [[dists preds] (dag-dp g rel from zero add #(neg? (cmp %1 %2)))]
             (when (contains? dists to)
               {:nodes  (reconstruct-path to from preds)
                :weight (get dists to)}))))))))

(defn single-source-distances
  "Computes shortest distances from `from` to all reachable nodes in `dag`
   (supports negative edge weights and custom weight algebras) in O(V + E) time.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{node dist ...}`, or `{}` if `from` is not present."
  ([dag from]
   (single-source-distances dag from {}))
  ([dag from opts]
   (let [g (unwrap dag)]
     (if-not (model/has-node? g from)
       {}
       (let [zero (get opts :zero 0)
             add  (get opts :add +)
             cmp  (get opts :compare compare)
             rel  (drop-while #(not= % from) (topological-sort dag))]
         (first (dag-dp g rel from zero add #(neg? (cmp %1 %2)))))))))

;; =============================================================================
;; Structural Queries: Sources, Sinks, Ancestors, Descendants, Path Count, LCA
;; =============================================================================

(defn sources
  "Returns a vector of all source nodes (`in-degree == 0`) in `dag`. O(V)."
  [dag]
  (let [g (unwrap dag)]
    (filterv #(zero? (model/in-degree g %)) (keys (:nodes g)))))

(defn sinks
  "Returns a vector of all sink nodes (`out-degree == 0`) in `dag`. O(V)."
  [dag]
  (let [g (unwrap dag)]
    (filterv #(zero? (model/out-degree g %)) (keys (:nodes g)))))

(defn- reachable-set
  [adj start]
  (loop [frontier (q/enqueue q/empty-queue start)
         visited  #{start}]
    (if-let [[u rest-q] (q/dequeue frontier)]
      (let [[q' v'] (reduce (fn [[qa va] nb]
                              (if (contains? va nb)
                                [qa va]
                                [(q/enqueue qa nb) (conj va nb)]))
                            [rest-q visited]
                            (keys (get adj u)))]
        (recur q' v'))
      visited)))

(defn ancestors
  "Returns the set of all ancestors of `node` in `dag` (including `node` itself),
   or `#{}` if `node` is not in `dag`. O(V + E)."
  [dag node]
  (let [g (unwrap dag)]
    (if (model/has-node? g node)
      (reachable-set (:in-edges g) node)
      #{})))

(defn descendants
  "Returns the set of all descendants of `node` in `dag` (including `node` itself),
   or `#{}` if `node` is not in `dag`. O(V + E)."
  [dag node]
  (let [g (unwrap dag)]
    (if (model/has-node? g node)
      (reachable-set (:out-edges g) node)
      #{})))

(defn path-count
  "Counts the exact number of distinct directed paths from `from` to `to` in
   `dag` in O(V + E) time (uses arbitrary-precision arithmetic on CLJ)."
  [dag from to]
  (let [g (unwrap dag)]
    (if-not (and (model/has-node? g from) (model/has-node? g to))
      0
      (let [rel (drop-while #(not= % from) (topological-sort dag))
            cnts (reduce (fn [cm u]
                           (let [cu (get cm u 0)]
                             (if (zero? cu)
                               cm
                               (reduce (fn [m v]
                                         (assoc m v (#?(:clj +' :cljs +) (get m v 0) cu)))
                                       cm
                                       (keys (get-in g [:out-edges u]))))))
                         {from 1}
                         rel)]
        (get cnts to 0)))))

(defn lowest-common-ancestors
  "Returns the set of all Lowest Common Ancestors (LCAs) of `node-a` and `node-b`
   in `dag` — common ancestors that are not proper ancestors of any other common
   ancestor. Returns `#{}` if either node is missing or no common ancestor exists.

   Time complexity: O(V + E)."
  [dag node-a node-b]
  (let [g (unwrap dag)]
    (if-not (and (model/has-node? g node-a) (model/has-node? g node-b))
      #{}
      (let [common (set/intersection (ancestors dag node-a)
                                     (ancestors dag node-b))]
        ;; A common ancestor `u` is NOT an LCA iff it has at least one outgoing
        ;; edge to another common ancestor `v` (since `common` is upward-closed:
        ;; if `u` reaches `w in common`, the first step along the path is also in `common`!).
        (reduce (fn [acc u]
                  (if (some #(contains? common %) (keys (get-in g [:out-edges u])))
                    acc
                    (conj acc u)))
                #{}
                common)))))
