(ns jaal.centrality
  "Graph centrality algorithms:
   - `degree` & `degree-total`
   - `closeness` (with optional Wasserman-Faust correction `:wf-improved?`)
   - `harmonic`
   - `betweenness` & `edge-betweenness` (Brandes' algorithm)
   - `pagerank` (dangling-node aware power iteration)
   - `hits` (Kleinberg's Hubs & Authorities)
   - `eigenvector`, `katz`, and `alpha` (Bonacich) centrality"
  (:require [clojure.math :as math]
            [jaal.model :as model]
            [jaal.pathfinding.brandes :as brandes]
            [jaal.pathfinding.dijkstra :as dijkstra]))

;; =============================================================================
;; Degree Centrality
;; =============================================================================

(defn degree
  "Computes degree centrality for every node in `g`.

   `opts` (optional map):
   - `:mode`        — `:total` (default), `:out`, or `:in`
   - `:normalized?` — divide by `n - 1` (default `true`; returns `0.0` when `n <= 1`)

   Time complexity: O(V)."
  ([g] (degree g {}))
  ([g opts]
   (let [mode  (get opts :mode :total)
         norm? (get opts :normalized? true)
         _     (when-not (contains? #{:total :out :in} mode)
                 (throw (ex-info (str "Expected :mode :total, :out, or :in, got: " (pr-str mode))
                                 {:mode mode})))
         nodes (keys (:nodes g))
         n     (count nodes)
         undir? (model/undirected? g)
         denom (if norm? (double (dec n)) 1.0)]
     (if (and norm? (<= n 1))
       (zipmap nodes (repeat 0.0))
       (reduce (fn [acc u]
                 (let [cnt (cond
                             undir?         (model/out-degree g u)
                             (= mode :out)  (model/out-degree g u)
                             (= mode :in)   (model/in-degree g u)
                             :else          (+ (model/in-degree g u) (model/out-degree g u)))]
                   (assoc acc u (/ (double cnt) denom))))
               {}
               nodes)))))

(defn degree-total
  "Convenience alias for `(degree g {:mode :total})`."
  [g]
  (degree g {:mode :total}))

;; =============================================================================
;; Closeness & Harmonic Centrality
;; =============================================================================

(defn closeness
  "Computes closeness centrality for all nodes in `g`:
   `C(v) = (n - 1) / sum_{u != v} d(v, u)`.

   `opts` (optional map):
   - `:wf-improved?` — apply Wasserman-Faust correction on disconnected graphs
                       (default `false`, where unreachable nodes yield `0.0`)
   - `:zero`, `:add`, `:compare`, `:to-float` — custom weight algebra

   Time complexity: O(V * (V + E) log V)."
  ([g] (closeness g {}))
  ([g opts]
   (let [nodes    (keys (:nodes g))
         n        (count nodes)
         to-float (get opts :to-float double)
         wf?      (boolean (get opts :wf-improved? false))]
     (if (<= n 1)
       (zipmap nodes (repeat 0.0))
       (reduce (fn [acc u]
                 (let [dists     (dijkstra/single-source-distances g u opts)
                       reachable (count dists)
                       total-d   (reduce-kv (fn [s v d]
                                              (if (= v u) s (+ s (to-float d))))
                                            0.0
                                            dists)
                       score     (cond
                                   (or (<= reachable 1) (<= total-d 0.0))
                                   0.0

                                   (and (< reachable n) (not wf?))
                                   0.0

                                   (< reachable n)
                                   (* (/ (double (dec reachable)) total-d)
                                      (/ (double (dec reachable)) (double (dec n))))

                                   :else
                                   (/ (double (dec n)) total-d))]
                   (assoc acc u score)))
               {}
               nodes)))))

(defn harmonic
  "Computes harmonic centrality for all nodes in `g`:
   `H(v) = sum_{u != v, d(v,u) > 0} (1 / d(v, u)) / (n - 1)`.
   Naturally well-defined for disconnected graphs.

   `opts`: `:zero`, `:add`, `:compare`, `:to-float`.
   Time complexity: O(V * (V + E) log V)."
  ([g] (harmonic g {}))
  ([g opts]
   (let [nodes    (keys (:nodes g))
         n        (count nodes)
         to-float (get opts :to-float double)]
     (if (<= n 1)
       (zipmap nodes (repeat 0.0))
       (let [denom (double (dec n))]
         (reduce (fn [acc u]
                   (let [dists (dijkstra/single-source-distances g u opts)
                         sum-r (reduce-kv (fn [s v d]
                                            (if (= v u)
                                              s
                                              (let [df (to-float d)]
                                                (if (pos? df) (+ s (/ 1.0 df)) s))))
                                          0.0
                                          dists)]
                     (assoc acc u (/ sum-r denom))))
                 {}
                 nodes))))))

;; =============================================================================
;; Betweenness Centrality (Node & Edge via Brandes)
;; =============================================================================

(defn betweenness
  "Computes shortest-path betweenness centrality for all nodes in `g` using
   Brandes' algorithm.

   `opts` (optional map):
   - `:normalized?` — divide by `(n-1)*(n-2)/2` (undirected) or `(n-1)*(n-2)`
                      (directed); default `false`
   - `:zero`, `:add`, `:compare` — custom weight algebra

   Time complexity: O(V * (V + E) log V)."
  ([g] (betweenness g {}))
  ([g opts]
   (let [nodes  (keys (:nodes g))
         n      (count nodes)
         undir? (model/undirected? g)
         norm?  (boolean (get opts :normalized? false))
         raw    (reduce (fn [acc s]
                          (let [disc (brandes/discovery g s opts)
                                deps (dissoc (brandes/accumulate-node-dependencies disc) s)]
                            (reduce-kv (fn [m v d] (update m v + d)) acc deps)))
                        (zipmap nodes (repeat 0.0))
                        nodes)
         scale  (cond
                  (and norm? (> n 2))
                  (/ 1.0 (double (* (dec n) (- n 2))))

                  norm?
                  0.0

                  undir?
                  0.5

                  :else
                  1.0)]
     ;; Note: for undirected normalized, raw counts each pair twice AND
     ;; normalizing divides undirected betweenness by (n-1)(n-2)/2, so
     ;; raw * 0.5 / ((n-1)(n-2)/2) == raw / ((n-1)(n-2))!
     (reduce-kv (fn [m u v] (assoc m u (* v scale))) {} raw))))

(defn edge-betweenness
  "Computes shortest-path edge betweenness centrality using Brandes' algorithm.

   Returns `{edge-key score}` where `edge-key` is `[u v]` for directed graphs
   and `(hash-set u v)` for undirected graphs.
   `opts`: `:normalized?` (default `false`), `:zero`, `:add`, `:compare`."
  ([g] (edge-betweenness g {}))
  ([g opts]
   (let [nodes  (keys (:nodes g))
         n      (count nodes)
         dir?   (model/directed? g)
         norm?  (boolean (get opts :normalized? false))
         init-e (if dir?
                  (into {} (for [[u nbrs] (:out-edges g) v (keys nbrs)] [[u v] 0.0]))
                  (into {} (for [[u nbrs] (:out-edges g) v (keys nbrs)] [(hash-set u v) 0.0])))
         raw    (reduce (fn [acc s]
                          (let [disc  (brandes/discovery g s opts)
                                edeps (brandes/accumulate-edge-dependencies disc dir?)]
                            (reduce-kv (fn [m ek d] (update m ek (fnil + 0.0) d)) acc edeps)))
                        init-e
                        nodes)
         scale  (cond
                  (and norm? (> n 1))
                  (/ 1.0 (double (* n (dec n))))

                  norm?
                  0.0

                  (not dir?)
                  0.5

                  :else
                  1.0)]
     (reduce-kv (fn [m ek v] (assoc m ek (* v scale))) {} raw))))

;; =============================================================================
;; PageRank
;; =============================================================================

(defn pagerank
  "Computes PageRank scores for all nodes in `g` via power iteration with
   uniform dangling-node redistribution (scores sum to `1.0`).

   `opts` (optional map):
   - `:damping`        — damping factor (default `0.85`)
   - `:max-iterations` — iteration cap (default `100`)
   - `:tolerance`      — L1 convergence threshold (default `1e-6`)

   Time complexity: O(k * (V + E))."
  ([g] (pagerank g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (if (zero? n)
       {}
       (let [d         (double (get opts :damping 0.85))
             max-iter  (get opts :max-iterations 100)
             tol       (double (get opts :tolerance 1e-6))
             base      (/ (- 1.0 d) (double n))
             out-edges (:out-edges g)
             in-edges  (:in-edges g)
             out-degs  (reduce (fn [m u] (assoc m u (count (get out-edges u)))) {} nodes)
             dangling  (filterv #(zero? (get out-degs %)) nodes)
             init-pr   (zipmap nodes (repeat (/ 1.0 (double n))))]
         (loop [iter 0
                pr   init-pr]
           (if (>= iter max-iter)
             pr
             (let [dang-sum   (reduce (fn [s u] (+ s (get pr u))) 0.0 dangling)
                   dang-share (* d (/ dang-sum (double n)))
                   next-pr    (reduce (fn [m u]
                                        (let [in-sum (reduce (fn [s v]
                                                               (+ s (/ (get pr v)
                                                                       (double (get out-degs v)))))
                                                             0.0
                                                             (keys (get in-edges u)))]
                                          (assoc m u (+ base dang-share (* d in-sum)))))
                                      {}
                                      nodes)
                   diff       (reduce (fn [s u] (+ s (abs (- (get next-pr u) (get pr u)))))
                                      0.0
                                      nodes)]
               (if (< diff tol)
                 next-pr
                 (recur (inc iter) next-pr))))))))))

;; =============================================================================
;; HITS (Hubs & Authorities)
;; =============================================================================

(defn- l2-normalize
  [m]
  (let [norm (math/sqrt (reduce (fn [s v] (+ s (* v v))) 0.0 (vals m)))]
    (if (pos? norm)
      (reduce-kv (fn [acc k v] (assoc acc k (/ v norm))) {} m)
      m)))

(defn hits
  "Computes Kleinberg's HITS (Hyperlink-Induced Topic Search) hub and authority
   scores via L2-normalized power iteration.

   `opts`: `:max-iterations` (default `100`), `:tolerance` (default `1e-6`).
   Returns `{:hubs {node score}, :authorities {node score}}`."
  ([g] (hits g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (if (zero? n)
       {:hubs {} :authorities {}}
       (let [max-iter  (get opts :max-iterations 100)
             tol       (double (get opts :tolerance 1e-6))
             out-edges (:out-edges g)
             in-edges  (:in-edges g)
             init-val  (/ 1.0 (math/sqrt (double n)))
             init-map  (zipmap nodes (repeat init-val))]
         (loop [iter  0
                hubs  init-map
                auths init-map]
           (if (>= iter max-iter)
             {:hubs hubs :authorities auths}
             (let [auths' (l2-normalize
                           (reduce (fn [m u]
                                     (assoc m u (reduce (fn [s v] (+ s (get hubs v)))
                                                        0.0
                                                        (keys (get in-edges u)))))
                                   {}
                                   nodes))
                   hubs'  (l2-normalize
                           (reduce (fn [m u]
                                     (assoc m u (reduce (fn [s v] (+ s (get auths' v)))
                                                        0.0
                                                        (keys (get out-edges u)))))
                                   {}
                                   nodes))
                   diff   (+ (reduce (fn [s u] (+ s (abs (- (get hubs' u) (get hubs u))))) 0.0 nodes)
                             (reduce (fn [s u] (+ s (abs (- (get auths' u) (get auths u))))) 0.0 nodes))]
               (if (< diff tol)
                 {:hubs hubs' :authorities auths'}
                 (recur (inc iter) hubs' auths'))))))))))

;; =============================================================================
;; Eigenvector, Katz & Alpha (Bonacich) Centrality
;; =============================================================================

(defn eigenvector
  "Computes eigenvector centrality via shifted L2-normalized power iteration
   (`(A + I) x`, which shares the exact eigenvectors of `A` while guaranteeing
   convergence on bipartite graphs).
   `opts`: `:max-iterations` (default `100`), `:tolerance` (default `1e-6`)."
  ([g] (eigenvector g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (if (zero? n)
       {}
       (let [max-iter (get opts :max-iterations 100)
             tol      (double (get opts :tolerance 1e-6))
             in-edges (:in-edges g)
             init-x   (zipmap nodes (repeat (/ 1.0 (math/sqrt (double n)))))]
         (loop [iter 0
                x    init-x]
           (if (>= iter max-iter)
             x
             (let [raw  (reduce (fn [m u]
                                  (assoc m u (+ (get x u)
                                                (reduce (fn [s v] (+ s (get x v)))
                                                        0.0
                                                        (keys (get in-edges u))))))
                                {}
                                nodes)
                   x'   (l2-normalize raw)
                   diff (reduce (fn [s u] (+ s (abs (- (get x' u) (get x u))))) 0.0 nodes)]
               (if (< diff tol)
                 x'
                 (recur (inc iter) x'))))))))))

(defn alpha
  "Computes Bonacich Alpha centrality: `x_i = alpha * sum_{j -> i} x_j + e_i`.

   `opts` (optional map):
   - `:alpha`          — attenuation factor (default `0.1`)
   - `:exo`            — exogenous weight: scalar number (default `1.0`) or map `{node val}`
   - `:max-iterations` — default `100`
   - `:tolerance`      — L1 convergence threshold (default `1e-6`)"
  ([g] (alpha g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (if (zero? n)
       {}
       (let [a        (double (get opts :alpha 0.1))
             exo      (get opts :exo 1.0)
             exo-fn   (if (map? exo)
                        (fn [u] (double (get exo u 0.0)))
                        (let [e (double exo)] (fn [_] e)))
             max-iter (get opts :max-iterations 100)
             tol      (double (get opts :tolerance 1e-6))
             in-edges (:in-edges g)
             init-x   (reduce (fn [m u] (assoc m u (exo-fn u))) {} nodes)]
         (loop [iter 0
                x    init-x]
           (if (>= iter max-iter)
             x
             (let [x'   (reduce (fn [m u]
                                  (let [in-sum (reduce (fn [s v] (+ s (get x v)))
                                                       0.0
                                                       (keys (get in-edges u)))]
                                    (assoc m u (+ (* a in-sum) (exo-fn u)))))
                                {}
                                nodes)
                   diff (reduce (fn [s u] (+ s (abs (- (get x' u) (get x u))))) 0.0 nodes)]
               (if (< diff tol)
                 x'
                 (recur (inc iter) x'))))))))))

(defn katz
  "Computes Katz centrality: `x_i = alpha * sum_{j -> i} x_j + beta`, optionally
   L2-normalized (`:normalized?` default `true`).

   `opts`: `:alpha` (default `0.1`), `:beta` (default `1.0`), `:normalized?`
   (default `true`), `:max-iterations` (default `100`), `:tolerance` (default `1e-6`)."
  ([g] (katz g {}))
  ([g opts]
   (let [raw (alpha g (assoc opts :exo (get opts :beta 1.0)))]
     (if (get opts :normalized? true)
       (l2-normalize raw)
       raw))))
