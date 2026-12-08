(ns jaal.community.metrics
  "Community quality metrics and graph clustering statistics:
   - Partition utilities: `normalize-partition`
   - Quality & comparison: `modularity`, `nmi` (Normalized Mutual Information)
   - Density: `density`, `community-density`, `average-community-density`
   - Clustering & triangles: `clustering-coefficient`,
     `average-clustering-coefficient`, `transitivity`, `count-triangles`,
     `triangles-per-node`"
  (:require [clojure.math :as math]
            [jaal.model :as model]))

;; =============================================================================
;; Partition Normalization Helper
;; =============================================================================

(defn normalize-partition
  "Normalizes `{node raw-comm-id}` into canonical result map:
   `{:assignments {node 0..k-1}, :communities {cid #{nodes}}, :num-communities k}`."
  [assignments]
  (if (empty? assignments)
    {:assignments {} :communities {} :num-communities 0}
    (let [[id-map _] (reduce-kv (fn [[im nxt] _ raw-c]
                                  (if (contains? im raw-c)
                                    [im nxt]
                                    [(assoc im raw-c nxt) (inc nxt)]))
                                [{} 0]
                                assignments)
          norm-asgn  (reduce-kv (fn [m u raw-c] (assoc m u (get id-map raw-c)))
                                {}
                                assignments)
          comms      (reduce-kv (fn [m u cid] (update m cid (fnil conj #{}) u))
                                {}
                                norm-asgn)]
      {:assignments     norm-asgn
       :communities     comms
       :num-communities (count comms)})))

(defn- extract-assignments
  [partition-or-map]
  (if (and (map? partition-or-map) (contains? partition-or-map :assignments))
    (:assignments partition-or-map)
    partition-or-map))

;; =============================================================================
;; Modularity (Newman-Girvan, Weighted, Optional Resolution Gamma)
;; =============================================================================

(defn modularity
  "Computes Newman-Girvan modularity `Q` of `partition` (either a result map
   with `:assignments` or a `{node comm-id}` map) on `g`.

   `opts` (optional map):
   - `:resolution` — resolution parameter `gamma` (default `1.0`)
   - `:weight-fn`  — extracts numeric weight from edge data (default `(fn [w] (if (number? w) (double w) 1.0))`)

   Returns `0.0` for empty or edgeless graphs."
  ([g partition] (modularity g partition {}))
  ([g partition opts]
   (let [asgn      (extract-assignments partition)
         gamma     (double (get opts :resolution 1.0))
         weight-fn (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
         out       (:out-edges g)
         undir?    (model/undirected? g)]
     (if undir?
       ;; Undirected: 2m = sum_{u,v} A_{uv} (self-loop counted twice to match standard degree)
       (let [[two-m degs]
             (reduce-kv (fn [[tm dm] u nbrs]
                          (let [du (reduce-kv (fn [s v w]
                                                (let [wf (weight-fn w)]
                                                  (+ s (if (= u v) (* 2.0 wf) wf))))
                                              0.0
                                              nbrs)]
                            [(+ tm du) (assoc dm u du)]))
                        [0.0 {}]
                        out)]
         (if (<= two-m 0.0)
           0.0
           (let [comm-tot (reduce-kv (fn [m u du]
                                       (if (contains? asgn u)
                                         (update m (get asgn u) (fnil + 0.0) du)
                                         m))
                                     {}
                                     degs)
                 comm-in  (reduce-kv (fn [m u nbrs]
                                       (let [cu (get asgn u ::none)]
                                         (if (= ::none cu)
                                           m
                                           (reduce-kv (fn [acc v w]
                                                        (if (= cu (get asgn v ::other))
                                                          (let [wf (weight-fn w)]
                                                            (update acc cu (fnil + 0.0)
                                                                    (if (= u v) (* 2.0 wf) wf)))
                                                          acc))
                                                      m
                                                      nbrs))))
                                     {}
                                     out)]
             (reduce-kv (fn [q cid tot]
                          (let [in-w (get comm-in cid 0.0)]
                            (+ q (- (/ in-w two-m)
                                    (* gamma (let [r (/ tot two-m)] (* r r)))))))
                        0.0
                        comm-tot))))
       ;; Directed modularity: Q = (1/m) sum_c [ e_cc - gamma * (out_c * in_c) / m ]
       (let [[m out-deg in-deg]
             (reduce-kv (fn [[tot od id] u nbrs]
                          (reduce-kv (fn [[t o i] v w]
                                       (let [wf (weight-fn w)]
                                         [(+ t wf)
                                          (update o u (fnil + 0.0) wf)
                                          (update i v (fnil + 0.0) wf)]))
                                     [tot od id]
                                     nbrs))
                        [0.0 {} {}]
                        out)]
         (if (<= m 0.0)
           0.0
           (let [comm-out (reduce-kv (fn [acc u d]
                                       (if (contains? asgn u)
                                         (update acc (get asgn u) (fnil + 0.0) d)
                                         acc))
                                     {}
                                     out-deg)
                 comm-in  (reduce-kv (fn [acc u d]
                                       (if (contains? asgn u)
                                         (update acc (get asgn u) (fnil + 0.0) d)
                                         acc))
                                     {}
                                     in-deg)
                 comm-int (reduce-kv (fn [acc u nbrs]
                                       (let [cu (get asgn u ::none)]
                                         (if (= ::none cu)
                                           acc
                                           (reduce-kv (fn [a v w]
                                                        (if (= cu (get asgn v ::other))
                                                          (update a cu (fnil + 0.0) (weight-fn w))
                                                          a))
                                                      acc
                                                      nbrs))))
                                     {}
                                     out)
                 all-cs   (into (set (keys comm-out)) (keys comm-in))]
             (reduce (fn [q cid]
                       (let [ec  (get comm-int cid 0.0)
                             oc  (get comm-out cid 0.0)
                             ic  (get comm-in cid 0.0)]
                         (+ q (- (/ ec m) (* gamma (/ (* oc ic) (* m m)))))))
                     0.0
                     all-cs))))))))

;; =============================================================================
;; Normalized Mutual Information (NMI)
;; =============================================================================

(defn- group-by-comm
  [asgn]
  (reduce-kv (fn [m u c] (update m c (fnil conj #{}) u)) {} asgn))

(defn- entropy
  [groups n]
  (let [nf (double n)]
    (reduce (fn [h members]
              (let [p (/ (double (count members)) nf)]
                (if (pos? p) (- h (* p (math/log p))) h)))
            0.0
            (vals groups))))

(defn nmi
  "Computes Normalized Mutual Information (NMI) in `[0.0, 1.0]` between two
   partitions `p1` and `p2` (either result maps or `{node comm-id}` maps).
   `1.0` indicates identical partitions (up to label permutation)."
  [p1 p2]
  (let [a1    (extract-assignments p1)
        a2    (extract-assignments p2)
        nodes (filterv #(contains? a2 %) (keys a1))
        n     (count nodes)]
    (if (zero? n)
      1.0
      (let [g1  (group-by-comm (select-keys a1 nodes))
            g2  (group-by-comm (select-keys a2 nodes))
            h1  (entropy g1 n)
            h2  (entropy g2 n)
            den (+ h1 h2)]
        (if (<= den 1e-12)
          1.0
          (let [nf (double n)
                mi (reduce (fn [acc s1]
                             (let [n1 (double (count s1))]
                               (reduce (fn [a s2]
                                         (let [ov (double (count (filter s2 s1)))]
                                           (if (pos? ov)
                                             (+ a (* (/ ov nf)
                                                     (math/log (/ (* ov nf) (* n1 (double (count s2)))))))
                                             a)))
                                       acc
                                       (vals g2))))
                           0.0
                           (vals g1))]
            (/ (* 2.0 mi) den)))))))

;; =============================================================================
;; Density & Community Density
;; =============================================================================

(defn density
  "Computes the edge density of `g` in `[0.0, 1.0]` (loopless simple edges
   divided by maximum possible edges; `0.0` when `order <= 1`)."
  [g]
  (let [n (model/order g)]
    (if (<= n 1)
      0.0
      (let [e     (reduce-kv (fn [acc u nbrs]
                               (+ acc (count (dissoc nbrs u))))
                             0
                             (:out-edges g))
            max-e (* n (dec n))]
        (/ (double e) (double max-e))))))

(defn community-density
  "Computes the internal edge density of a subset of nodes `node-set` inside `g`."
  [g node-set]
  (let [s (set node-set)
        k (count s)]
    (if (<= k 1)
      0.0
      (let [e (reduce (fn [acc u]
                        (+ acc (count (filter #(and (not= % u) (contains? s %))
                                              (keys (get-in g [:out-edges u]))))))
                      0
                      s)]
        (/ (double e) (double (* k (dec k))))))))

(defn average-community-density
  "Computes the average internal density across all communities in `partition`."
  [g partition]
  (let [groups (if (and (map? partition) (contains? partition :communities))
                 (vals (:communities partition))
                 (vals (group-by-comm (extract-assignments partition))))
        k      (count groups)]
    (if (zero? k)
      0.0
      (/ (reduce (fn [s grp] (+ s (community-density g grp))) 0.0 groups)
         (double k)))))

;; =============================================================================
;; Triangles, Clustering Coefficient & Transitivity
;; =============================================================================

(defn- simple-adj-sets
  [g]
  (let [undir? (model/undirected? g)]
    (reduce-kv (fn [m u _]
                 (let [out-n (keys (get-in g [:out-edges u]))
                       nbrs  (if undir?
                               (set out-n)
                               (into (set out-n) (keys (get-in g [:in-edges u]))))]
                   (assoc m u (disj nbrs u))))
               {}
               (:nodes g))))

(defn triangles-per-node
  "Returns `{node triangle-count}` for every vertex in `g` (treating edges as
   simple undirected adjacency)."
  [g]
  (let [adj (simple-adj-sets g)]
    (reduce-kv (fn [acc u nbrs]
                 (let [nv (vec nbrs)
                       k  (count nv)
                       ts (loop [i 0 cnt 0]
                            (if (>= i k)
                              cnt
                              (let [a    (nth nv i)
                                    anbr (get adj a #{})
                                    c'   (loop [j (inc i) c cnt]
                                           (if (>= j k)
                                             c
                                             (recur (inc j)
                                                    (if (contains? anbr (nth nv j)) (inc c) c))))]
                                (recur (inc i) (long c')))))]
                   (assoc acc u ts)))
               {}
               adj)))

(defn count-triangles
  "Returns the total number of distinct triangles in `g`."
  [g]
  (quot (reduce + 0 (vals (triangles-per-node g))) 3))

(defn clustering-coefficient
  "Computes the local clustering coefficient of `node` in `g` (`0.0` if absent
   or degree `< 2`)."
  [g node]
  (if-not (model/has-node? g node)
    0.0
    (let [adj  (simple-adj-sets g)
          nbrs (vec (get adj node #{}))
          k    (count nbrs)]
      (if (< k 2)
        0.0
        (let [closed (loop [i 0 cnt 0]
                       (if (>= i k)
                         cnt
                         (let [a    (nth nbrs i)
                               anbr (get adj a #{})
                               c'   (loop [j (inc i) c cnt]
                                      (if (>= j k)
                                        c
                                        (recur (inc j)
                                               (if (contains? anbr (nth nbrs j)) (inc c) c))))]
                           (recur (inc i) (long c')))))]
          (/ (double (* 2 closed)) (double (* k (dec k)))))))))

(defn average-clustering-coefficient
  "Computes the mean local clustering coefficient across all nodes in `g`."
  [g]
  (let [adj (simple-adj-sets g)
        n   (count adj)]
    (if (zero? n)
      0.0
      (let [tris (triangles-per-node g)]
        (/ (reduce-kv (fn [sum u nbrs]
                        (let [k (count nbrs)]
                          (if (< k 2)
                            sum
                            (+ sum (/ (double (* 2 (get tris u 0)))
                                      (double (* k (dec k))))))))
                      0.0
                      adj)
           (double n))))))

(defn transitivity
  "Computes the exact global clustering coefficient (transitivity) of `g`:
   `3 * triangles / wedges` (`0.0` if no wedges exist)."
  [g]
  (let [adj    (simple-adj-sets g)
        tris   (triangles-per-node g)
        wedges (reduce (fn [s nbrs]
                         (let [k (count nbrs)]
                           (+ s (quot (* k (dec k)) 2))))
                       0
                       (vals adj))]
    (if (zero? wedges)
      0.0
      (/ (double (reduce + 0 (vals tris))) (double wedges)))))
