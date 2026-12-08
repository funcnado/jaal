(ns ^:no-doc jaal.community.impl.label-propagation
  "Asynchronous Label Propagation Algorithm (LPA) for fast near-linear
   community detection (Raghavan, Albert & Kumara 2007)."
  (:require [jaal.community.metrics :as metrics]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

(defn- symmetric-weighted-adj
  [g weight-fn]
  (let [undir? (model/undirected? g)]
    (reduce-kv (fn [m u _]
                 (let [out-m (reduce-kv (fn [acc v w]
                                          (if (= u v) acc (assoc acc v (weight-fn w))))
                                        {}
                                        (get-in g [:out-edges u]))
                       full  (if undir?
                               out-m
                               (reduce-kv (fn [acc v w]
                                            (if (= u v) acc (update acc v (fnil + 0.0) (weight-fn w))))
                                          out-m
                                          (get-in g [:in-edges u])))]
                   (assoc m u full)))
               {}
               (:nodes g))))

(defn detect
  "Detects communities using asynchronous randomized Label Propagation.

   `opts` (optional map):
   - `:max-iterations` — default `100`
   - `:seed`           — optional integer seed for reproducible node ordering
   - `:weight-fn`      — numeric edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`.
   Time complexity: O(k * E)."
  ([g] (detect g {}))
  ([g opts]
   (let [nodes (vec (keys (:nodes g)))]
     (if (empty? nodes)
       (metrics/normalize-partition {})
       (let [max-iter  (get opts :max-iterations 100)
             weight-fn (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
             adj       (symmetric-weighted-adj g weight-fn)
             init-lbls (zipmap nodes (range))]
         (loop [iter 0
                lbls init-lbls
                st   (init-rng opts)]
           (if (>= iter max-iter)
             (metrics/normalize-partition lbls)
             (let [[order st1] (rng/shuffle st nodes)
                   [lbls' changed? st2]
                   (reduce (fn [[lm ch? s] u]
                             (let [nbrs (get adj u)]
                               (if (empty? nbrs)
                                 [lm ch? s]
                                 (let [scores (reduce-kv (fn [sc v w]
                                                           (update sc (get lm v) (fnil + 0.0) w))
                                                         {}
                                                         nbrs)
                                       max-sc (reduce max (vals scores))
                                       bests  (vec (keep (fn [[l v]] (when (>= v (- max-sc 1e-12)) l)) scores))
                                       [pick s'] (if (= 1 (count bests))
                                                   [(first bests) s]
                                                   (rng/rand-nth s bests))
                                       cur    (get lm u)]
                                   [(assoc lm u pick) (or ch? (not= cur pick)) s']))))
                           [lbls false st1]
                           order)]
               (if-not changed?
                 (metrics/normalize-partition lbls')
                 (recur (inc iter) lbls' st2))))))))))
