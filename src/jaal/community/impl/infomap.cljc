(ns ^:no-doc jaal.community.impl.infomap
  "Infomap information-theoretic community detection optimizing the two-level
   Map Equation L(M) over PageRank random-walk flow (Rosvall & Bergstrom 2008)."
  (:require [clojure.math :as math]
            [jaal.community.metrics :as metrics]
            [jaal.csr :as csr]
            [jaal.internal.rng :as rng]))

(defn- init-rng
  [opts]
  (rng/from-opts opts))

(def ^:private inv-ln2 (/ 1.0 (math/log 2.0)))

(defn- plogp
  [p]
  (if (> p 1e-15)
    (* p (math/log p) inv-ln2)
    0.0))

(defn- stationary-distribution
  "Power-iteration stationary distribution of the weighted random walk with
   teleportation probability `tau`. Dangling nodes (zero out-weight) teleport
   uniformly. Unlike `centrality/pagerank`, this honors edge weights, so the
   flow is consistent with the weighted edge flows used by the Map Equation."
  [nodes out weight-fn tau max-iters tol]
  (let [n    (double (count nodes))
        wout (reduce (fn [m u]
                       (assoc m u (reduce-kv (fn [s _ w] (+ s (weight-fn w))) 0.0 (get out u))))
                     {}
                     nodes)]
    (loop [p (zipmap nodes (repeat (/ 1.0 n))) i 0]
      (let [dangling (reduce (fn [s u] (if (pos? (get wout u)) s (+ s (get p u)))) 0.0 nodes)
            base     (+ (/ tau n) (/ (* (- 1.0 tau) dangling) n))
            p'       (reduce (fn [acc u]
                               (let [ow (get wout u)
                                     pu (get p u)]
                                 (if (pos? ow)
                                   (reduce-kv (fn [a v w]
                                                (update a v + (* (- 1.0 tau) pu (/ (weight-fn w) ow))))
                                              acc
                                              (get out u))
                                   acc)))
                             (zipmap nodes (repeat base))
                             nodes)
            delta    (reduce (fn [s u] (+ s (abs (- (get p' u) (get p u))))) 0.0 nodes)]
        (if (or (<= delta tol) (>= (inc i) max-iters))
          p'
          (recur p' (inc i)))))))

(defn- build-flow-graph
  "Computes steady-state PageRank `p_u` and directed edge flow `f(u -> v)`."
  [g tau max-pr-iters tol weight-fn]
  (let [nodes (vec (keys (:nodes g)))
        out   (:out-edges g)
        pr    (stationary-distribution nodes out weight-fn tau max-pr-iters tol)
        ;; Transition flow along each outgoing edge
        flows (reduce (fn [m u]
                        (let [nbrs  (get out u)
                              out-w (reduce-kv (fn [s _ w] (+ s (weight-fn w))) 0.0 nbrs)
                              pu    (get pr u 0.0)]
                          (if (pos? out-w)
                            (assoc m u (reduce-kv (fn [acc v w]
                                                    (assoc acc v (* (- 1.0 tau) pu (/ (weight-fn w) out-w))))
                                                  {}
                                                  nbrs))
                            (assoc m u {}))))
                      {}
                      nodes)]
    {:nodes nodes :pr pr :flows flows}))

(defn- map-equation
  "Evaluates the two-level Map Equation `L(M)` (bits per step) for `asgn`."
  [nodes pr flows tau asgn]
  (let [n       (double (count nodes))
        ;; Per-community size, sum(p_u), and exit flow q_i
        groups  (reduce-kv (fn [m u c] (update m c (fnil conj []) u)) {} asgn)
        sum-p-log-p (reduce (fn [s u] (+ s (plogp (get pr u 0.0)))) 0.0 nodes)
        [q-total sum-q-log-q sum-pc-log-pc]
        (reduce-kv
         (fn [[qt sq spc] _cid members]
           (let [m-set  (set members)
                 sz     (double (count members))
                 p-sum  (reduce (fn [s u] (+ s (get pr u 0.0))) 0.0 members)
                 ;; Edge exit flow + teleportation exit flow
                 edge-q (reduce (fn [s u]
                                  (reduce-kv (fn [acc v f]
                                               (if (contains? m-set v) acc (+ acc f)))
                                             s
                                             (get flows u)))
                                0.0
                                members)
                 tele-q (* tau p-sum (/ (- n sz) n))
                 qi     (+ edge-q tele-q)
                 p-circ (+ qi p-sum)]
             [(+ qt qi)
              (+ sq (plogp qi))
              (+ spc (plogp p-circ))]))
         [0.0 0.0 0.0]
         groups)]
    (+ (plogp q-total)
       (- (* 2.0 sum-q-log-q))
       (- sum-p-log-p)
       sum-pc-log-pc)))

(defn detect
  "Detects communities by minimizing the two-level Map Equation `L(M)` over
   PageRank random-walk flow.

   `opts` (optional map):
   - `:teleport-prob`  — PageRank teleportation probability `tau` (default `0.15`)
   - `:max-iterations` — optimization pass limit (default `100`)
   - `:tolerance`      — minimum code-length improvement (default `1e-6`)
   - `:seed`           — optional integer seed for deterministic node order
   - `:weight-fn`      — edge weight extractor (also used for the random-walk flow)

   `CSRGraph` inputs are converted with `csr/to-graph` first. Complexity: every
   candidate move re-evaluates the full Map Equation, so a pass costs roughly
   O(V * deg * (V + E)); intended for small and medium graphs.

   Returns `{:assignments {node cid}, :communities {cid #{nodes}},
            :num-communities k, :code-length L}`."
  ([g] (detect g {}))
  ([g0 opts]
   (let [g     (if (csr/csr? g0) (csr/to-graph g0) g0)
         nodes (vec (keys (:nodes g)))
         n     (count nodes)]
     (cond
       (zero? n)
       (assoc (metrics/normalize-partition {}) :code-length 0.0)

       (= n 1)
       (assoc (metrics/normalize-partition {(first nodes) 0}) :code-length 0.0)

       :else
       (let [tau       (double (get opts :teleport-prob 0.15))
             max-iters (get opts :max-iterations 100)
             tol       (double (get opts :tolerance 1e-6))
             weight-fn (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
             {:keys [pr flows]} (build-flow-graph g tau (max 100 max-iters) tol weight-fn)
             nbr-map   (reduce (fn [m u]
                                 (assoc m u (disj (into (set (keys (get-in g [:out-edges u])))
                                                        (keys (get-in g [:in-edges u])))
                                                  u)))
                               {}
                               nodes)
             init-asgn (zipmap nodes (range))
             init-L    (map-equation nodes pr flows tau init-asgn)]
         (loop [iter  0
                asgn  init-asgn
                cur-L init-L
                st    (init-rng opts)]
           (if (>= iter max-iters)
             (assoc (metrics/normalize-partition asgn) :code-length cur-L)
             (let [[order st1] (rng/shuffle st nodes)
                   [asgn' L' moved?]
                   (reduce
                    (fn [[am best-L mv?] u]
                      (let [cur-c (get am u)
                            cands (disj (set (map am (get nbr-map u))) cur-c)]
                        (if (empty? cands)
                          [am best-L mv?]
                          (let [[bc bL]
                                (reduce (fn [[_best-c min-L :as acc] cand-c]
                                          (let [cand-L (map-equation nodes pr flows tau (assoc am u cand-c))]
                                            (if (< cand-L (- min-L tol))
                                              [cand-c cand-L]
                                              acc)))
                                        [cur-c best-L]
                                        cands)]
                            (if (not= bc cur-c)
                              [(assoc am u bc) bL true]
                              [am best-L mv?])))))
                    [asgn cur-L false]
                    order)]
               (if-not moved?
                 (assoc (metrics/normalize-partition asgn') :code-length L')
                 (recur (inc iter) asgn' L' st1))))))))))
