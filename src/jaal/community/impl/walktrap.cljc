(ns ^:no-doc jaal.community.impl.walktrap
  "Walktrap hierarchical community detection using short random-walk transition
   probabilities and Ward agglomerative merging (Pons & Latapy 2006)."
  (:require [jaal.community.metrics :as metrics]
            [jaal.model :as model]))

(defn- build-transition-power
  "Computes `[idx->node adj-idx degs P^t]` where `P^t` is a vector of `n`
   probability vectors (`(nth P-t i)` = distribution after `t` random-walk steps
   from node index `i`)."
  [g walk-length weight-fn]
  (let [nodes  (vec (keys (:nodes g)))
        n      (count nodes)
        n->idx (zipmap nodes (range n))
        undir? (model/undirected? g)
        adj    (mapv (fn [u]
                       (let [out-m (reduce-kv (fn [acc v w]
                                                (if (= u v)
                                                  acc
                                                  (assoc acc (get n->idx v) (weight-fn w))))
                                              {}
                                              (get-in g [:out-edges u]))]
                         (if undir?
                           out-m
                           (reduce-kv (fn [acc v w]
                                        (if (= u v)
                                          acc
                                          (update acc (get n->idx v) (fnil + 0.0) (weight-fn w))))
                                      out-m
                                      (get-in g [:in-edges u])))))
                     nodes)
        ;; Degree vector (with self-loop weight 1.0 added per Pons & Latapy to prevent bipartite oscillation)
        degs   (mapv (fn [nbrs] (+ 1.0 (reduce + 0.0 (vals nbrs)))) adj)
        ;; One step transition: P[i, j] = w_ij / deg[i] (and P[i, i] = 1.0 / deg[i])
        step-vec
        (fn [row]
          (let [acc (transient (vec (repeat n 0.0)))]
            (loop [j 0 a acc]
              (if (>= j n)
                (persistent! a)
                (let [pj (nth row j)]
                  (if (zero? pj)
                    (recur (inc j) a)
                    (let [dj (nth degs j)
                          a1 (assoc! a j (+ (nth a j) (/ pj dj)))
                          a2 (reduce-kv (fn [ta k w]
                                          (assoc! ta k (+ (nth ta k) (* pj (/ w dj)))))
                                        a1
                                        (nth adj j))]
                      (recur (inc j) a2))))))))
        p-t    (mapv (fn [i]
                       (let [e-i (assoc (vec (repeat n 0.0)) i 1.0)]
                         (loop [t 0 cur e-i]
                           (if (>= t walk-length)
                             cur
                             (recur (inc t) (step-vec cur))))))
                     (range n))]
    {:nodes nodes :adj adj :degs degs :p-t p-t}))

(defn- ward-delta
  "Computes Pons & Latapy Ward merge cost `delta_sigma(C1, C2)`."
  [p1 s1 p2 s2 degs n]
  (let [dist-sq (loop [k 0 acc 0.0]
                  (if (>= k n)
                    acc
                    (let [diff (- (nth p1 k) (nth p2 k))]
                      (recur (inc k) (+ acc (/ (* diff diff) (nth degs k)))))))]
    (* (/ 1.0 (double n))
       (/ (double (* s1 s2)) (double (+ s1 s2)))
       dist-sq)))

(defn- merge-profiles
  [p1 s1 p2 s2 n]
  (let [tot (double (+ s1 s2))
        w1  (/ (double s1) tot)
        w2  (/ (double s2) tot)]
    (mapv (fn [k] (+ (* w1 (nth p1 k)) (* w2 (nth p2 k)))) (range n))))

(defn- snapshot-partition
  [nodes active-comms]
  (let [asgn (reduce-kv (fn [m cid {:keys [members]}]
                          (reduce (fn [a idx] (assoc a (nth nodes idx) cid)) m members))
                        {}
                        active-comms)]
    (metrics/normalize-partition asgn)))

(defn detect-hierarchical
  "Runs full hierarchical Walktrap clustering, returning
   `{:levels [level-0 ... final-level]}` ordered from finest (singleton) to
   coarsest partition.

   `opts` (optional map):
   - `:walk-length` — random walk steps `t` (default `4`)
   - `:weight-fn`   — numeric edge weight extractor"
  ([g] (detect-hierarchical g {}))
  ([g opts]
   (let [walk-len  (get opts :walk-length 4)
         weight-fn (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))
         _         (when-not (and (integer? walk-len) (pos? walk-len))
                     (throw (ex-info (str "Expected positive integer :walk-length, got: " (pr-str walk-len))
                                     {:walk-length walk-len})))
         n         (model/order g)]
     (cond
       (zero? n) {:levels [(metrics/normalize-partition {})]}
       (= n 1)   {:levels [(metrics/normalize-partition {(first (keys (:nodes g))) 0})]}
       :else
       (let [{:keys [nodes adj degs p-t]} (build-transition-power g walk-len weight-fn)
             init-comms (into {} (for [i (range n)]
                                   [i {:members #{i}
                                       :size    1
                                       :profile (nth p-t i)
                                       :nbrs    (set (keys (nth adj i)))}]))]
         (loop [comms  init-comms
                next-c n
                levels [(snapshot-partition nodes init-comms)]]
           ;; Find best adjacent community pair minimizing Ward delta
           (let [best (reduce-kv
                       (fn [b c1 {:keys [profile size nbrs]}]
                         (reduce (fn [b2 c2]
                                   (if (and (contains? comms c2) (< c1 c2))
                                     (let [{p2 :profile s2 :size} (get comms c2)
                                           cost (ward-delta profile size p2 s2 degs n)]
                                       (if (or (nil? b2) (< cost (:cost b2)))
                                         {:c1 c1 :c2 c2 :cost cost}
                                         b2))
                                     b2))
                                 b
                                 nbrs))
                       nil
                       comms)]
             (if (nil? best)
               {:levels levels}
               (let [{:keys [c1 c2]} best
                     {m1 :members s1 :size p1 :profile n1 :nbrs} (get comms c1)
                     {m2 :members s2 :size p2 :profile n2 :nbrs} (get comms c2)
                     merged-nbrs (disj (into n1 n2) c1 c2)
                     merged-comm {:members (into m1 m2)
                                  :size    (+ s1 s2)
                                  :profile (merge-profiles p1 s1 p2 s2 n)
                                  :nbrs    merged-nbrs}
                     comms1      (-> comms (dissoc c1 c2) (assoc next-c merged-comm))
                     ;; Redirect neighbors of c1 / c2 to next-c
                     comms2      (reduce (fn [cm nb]
                                           (if (contains? cm nb)
                                             (update-in cm [nb :nbrs] #(-> % (disj c1 c2) (conj next-c)))
                                             cm))
                                         comms1
                                         merged-nbrs)]
                 (recur comms2 (inc next-c) (conj levels (snapshot-partition nodes comms2))))))))))))

(defn detect
  "Detects communities using the Walktrap algorithm.

   `opts` (optional map):
   - `:walk-length`        — random walk steps `t` (default `4`)
   - `:target-communities` — optional target community count (if omitted, picks
                             the dendrogram level maximizing modularity)
   - `:weight-fn`          — edge weight extractor

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`."
  ([g] (detect g {}))
  ([g opts]
   (let [levels (:levels (detect-hierarchical g opts))
         target (:target-communities opts)]
     (if (some? target)
       (or (some #(when (<= (:num-communities %) target) %) levels)
           (peek levels))
       (first
        (reduce (fn [[best best-q :as acc] lvl]
                  (let [q (metrics/modularity g lvl)]
                    (if (or (nil? best) (> q best-q)) [lvl q] acc)))
                [nil nil]
                levels))))))
