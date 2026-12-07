(ns jaal.community.infomap
  "Infomap information-theoretic community detection optimizing the two-level
   Map Equation L(M) over PageRank random-walk flow (Rosvall & Bergstrom 2008)."
  (:require [clojure.math :as math]
            [jaal.centrality :as centrality]
            [jaal.community.metrics :as metrics]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

(def ^:private inv-ln2 (/ 1.0 (math/log 2.0)))

(defn- plogp
  [p]
  (if (> p 1e-15)
    (* p (* (math/log p) inv-ln2))
    0.0))

(defn- build-flow-graph
  "Computes steady-state PageRank `p_u` and directed edge flow `f(u -> v)`."
  [g tau max-pr-iters tol weight-fn]
  (let [nodes (vec (keys (:nodes g)))
        pr    (centrality/pagerank g {:damping        (- 1.0 tau)
                                      :max-iterations max-pr-iters
                                      :tolerance      tol})
        out   (:out-edges g)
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
         (fn [[qt sq spc] cid members]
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
   - `:weight-fn`      — edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}},
            :num-communities k, :code-length L}`."
  ([g] (detect g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))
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
                                (reduce (fn [[best-c min-L :as acc] cand-c]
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
