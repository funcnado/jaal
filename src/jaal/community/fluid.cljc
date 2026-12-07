(ns jaal.community.fluid
  "Asynchronous Fluid Communities algorithm for finding an exact number `k` of
   communities via fluid-density propagation (Pares et al. 2017)."
  (:require [jaal.community.metrics :as metrics]
            [jaal.internal.rng :as rng]
            [jaal.model :as model]))

(defn- init-rng
  [opts]
  (rng/create (if (some? (:seed opts))
                (:seed opts)
                (rand-int 2147483647))))

(defn- undirected-adj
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

(defn detect
  "Detects up to `k` communities using Asynchronous Fluid Communities.

   `opts` (optional map):
   - `:k` (or `:target-communities`) — target number of communities >= 1 (default `2`)
   - `:max-iterations`               — maximum propagation passes (default `100`)
   - `:seed`                         — optional integer seed for reproducible execution

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities m}`."
  ([g] (detect g {}))
  ([g opts]
   (let [target    (get opts :k (get opts :target-communities 2))
         max-iters (get opts :max-iterations 100)]
     (when-not (and (integer? target) (>= target 1))
       (throw (ex-info (str "Expected integer :k >= 1, got: " (pr-str target)) {:k target})))
     (when-not (and (integer? max-iters) (>= max-iters 0))
       (throw (ex-info (str "Expected non-negative integer :max-iterations, got: " (pr-str max-iters))
                       {:max-iterations max-iters})))
     (let [nodes (vec (keys (:nodes g)))
           n     (count nodes)
           k     (min target n)]
       (cond
         (zero? k) (metrics/normalize-partition {})
         (= k 1)   (metrics/normalize-partition (zipmap nodes (repeat 0)))
         :else
         (let [adj          (undirected-adj g)
               [shuf st0]   (rng/shuffle (init-rng opts) nodes)
               seeds        (subvec shuf 0 k)
               init-asgn    (into {} (map-indexed (fn [i u] [u i]) seeds))
               init-sizes   (into {} (for [i (range k)] [i 1]))]
           (loop [iter  0
                  asgn  init-asgn
                  sizes init-sizes
                  st    st0]
             (if (>= iter max-iters)
               ;; Assign any still-unreached (disconnected) nodes to smallest communities
               (let [final-asgn (reduce (fn [am u]
                                          (if (contains? am u)
                                            am
                                            (let [smallest (key (apply min-key val sizes))]
                                              (assoc am u smallest))))
                                        asgn
                                        nodes)]
                 (metrics/normalize-partition final-asgn))
               (let [[order st1] (rng/shuffle st nodes)
                     [asgn' sizes' changed? st2]
                     (reduce
                      (fn [[am sz ch? s] u]
                        (let [cur-c (get am u)
                              ;; Protect a singleton fluid from vanishing!
                              locked? (and (some? cur-c) (= 1 (get sz cur-c 0)))
                              nbrs    (get adj u)]
                          (if locked?
                            [am sz ch? s]
                            ;; Sum fluid densities (1 / size(c)) over u + its assigned neighbors
                            (let [cand-nodes (if (some? cur-c) (conj nbrs u) nbrs)
                                  densities  (reduce (fn [dm v]
                                                       (if-let [cv (get am v)]
                                                         (let [sz-c (get sz cv 1)]
                                                           (update dm cv (fnil + 0.0) (/ 1.0 (double sz-c))))
                                                         dm))
                                                     {}
                                                     cand-nodes)]
                              (if (empty? densities)
                                [am sz ch? s]
                                (let [max-d (reduce max (vals densities))
                                      bests (vec (keep (fn [[c d]] (when (>= d (- max-d 1e-12)) c))
                                                       densities))
                                      [pick s'] (if (= 1 (count bests))
                                                  [(first bests) s]
                                                  (rng/rand-nth s bests))]
                                  (if (= pick cur-c)
                                    [am sz ch? s']
                                    (let [sz1 (if (some? cur-c) (update sz cur-c dec) sz)
                                          sz2 (update sz1 pick (fnil inc 0))]
                                      [(assoc am u pick) sz2 true s']))))))))
                      [asgn sizes false st1]
                      order)]
                 (if (and (not changed?) (= (count asgn') n))
                   (metrics/normalize-partition asgn')
                   (recur (inc iter) asgn' sizes' st2)))))))))))
