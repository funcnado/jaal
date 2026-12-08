(ns ^:no-doc jaal.pathfinding.impl.dijkstra
  "Dijkstra's single-source shortest path and widest (maximum bottleneck) path
   algorithms for graphs with non-negative edge weights.

   Time complexity: O((V + E) log V). Space complexity: O(V)."
  (:require [jaal.internal.pairing-heap :as pq]
            [jaal.model :as model]
            [jaal.pathfinding.impl.a-star :as a-star]
            [jaal.pathfinding.path :as path]))

(defn shortest-path
  "Finds the shortest path from `from` to `to` in `g` (non-negative weights).
   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:nodes [from ... to], :weight total}`, or `nil` if unreachable."
  ([g from to]
   (shortest-path g from to {}))
  ([g from to opts]
   (when (and (model/has-node? g from) (model/has-node? g to))
     (let [zero (get opts :zero 0)]
       (if (= from to)
         (path/make-path [from] zero)
         (let [add    (get opts :add +)
               cmp    (get opts :compare compare)
               out    (:out-edges g)
               pq-cmp (fn [[d1 _] [d2 _]] (<= (cmp d1 d2) 0))]
           (loop [frontier (pq/push (pq/heap pq-cmp) [zero from])
                  dists    (transient {from zero})
                  parents  (transient {})
                  settled  (transient #{})]
             (when-let [[[d-curr curr] rest-pq] (pq/pop frontier)]
               (cond
                 (= curr to)
                 (path/make-path (path/reconstruct-nodes (persistent! parents) from to) d-curr)

                 (contains? settled curr)
                 (recur rest-pq dists parents settled)

                 :else
                 (let [settled' (conj! settled curr)
                       [pq' dists' parents']
                       (reduce-kv (fn [[q-acc ds ps] nxt w]
                                    (if (contains? settled' nxt)
                                      [q-acc ds ps]
                                      (let [cand (add d-curr w)
                                            prev (get ds nxt ::inf)]
                                        (if (or (= ::inf prev) (neg? (cmp cand prev)))
                                          [(pq/push q-acc [cand nxt])
                                           (assoc! ds nxt cand)
                                           (assoc! ps nxt curr)]
                                          [q-acc ds ps]))))
                                  [rest-pq dists parents]
                                  (get out curr {}))]
                   (recur pq' dists' parents' settled')))))))))))

(defn implicit-shortest-path
  "Finds a shortest path in an implicit weighted graph using Dijkstra's algorithm.
   `successors-fn` returns `[next-state weight]` pairs; `goal-pred` tests goal states.
   `opts` supports `:zero`, `:add`, `:compare`, and `:key-fn`."
  ([from successors-fn goal-pred]
   (implicit-shortest-path from successors-fn goal-pred {}))
  ([from successors-fn goal-pred opts]
   (let [zero (get opts :zero 0)]
     (a-star/implicit-shortest-path from successors-fn goal-pred (fn [_] zero) opts))))

(defn single-source-distances
  "Computes shortest-path distances from `from` to all reachable nodes in `g`.
   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns a map `{node-id distance}`, or `{}` if `from` is not in `g`."
  ([g from]
   (single-source-distances g from {}))
  ([g from opts]
   (if-not (model/has-node? g from)
     {}
     (let [zero   (get opts :zero 0)
           add    (get opts :add +)
           cmp    (get opts :compare compare)
           out    (:out-edges g)
           pq-cmp (fn [[d1 _] [d2 _]] (<= (cmp d1 d2) 0))]
       (loop [frontier (pq/push (pq/heap pq-cmp) [zero from])
              dists    (transient {from zero})
              settled  (transient #{})]
         (if-let [[[d-curr curr] rest-pq] (pq/pop frontier)]
           (if (contains? settled curr)
             (recur rest-pq dists settled)
             (let [settled' (conj! settled curr)
                   [pq' dists']
                   (reduce-kv (fn [[q-acc ds] nxt w]
                                (if (contains? settled' nxt)
                                  [q-acc ds]
                                  (let [cand (add d-curr w)
                                        prev (get ds nxt ::inf)]
                                    (if (or (= ::inf prev) (neg? (cmp cand prev)))
                                      [(pq/push q-acc [cand nxt]) (assoc! ds nxt cand)]
                                      [q-acc ds]))))
                              [rest-pq dists]
                              (get out curr {}))]
               (recur pq' dists' settled')))
           (persistent! dists)))))))

(defn widest-path
  "Finds the maximum-capacity (bottleneck) path from `from` to `to` in `g`,
   maximizing the minimum edge weight along the path.

   `opts` (optional map): `:compare` (default `compare`).
   Returns `{:nodes [from ... to], :weight bottleneck}`, or `nil` if unreachable.
   When `from == to` (and present in `g`), returns `{:nodes [from], :weight nil}`."
  ([g from to]
   (widest-path g from to {}))
  ([g from to opts]
   (when (and (model/has-node? g from) (model/has-node? g to))
     (if (= from to)
       (path/make-path [from] nil)
       (let [cmp     (get opts :compare compare)
             out     (:out-edges g)
             ;; ::inf represents unbounded initial capacity at source
             cap-cmp (fn [c1 c2]
                       (cond
                         (= c1 c2) 0
                         (= ::inf c1) 1
                         (= ::inf c2) -1
                         :else (cmp c1 c2)))
             cap-min (fn [c1 c2]
                       (if (<= (cap-cmp c1 c2) 0) c1 c2))
             pq-cmp  (fn [[c1 _] [c2 _]] (>= (cap-cmp c1 c2) 0))]
         (loop [frontier (pq/push (pq/heap pq-cmp) [::inf from])
                caps     {from ::inf}
                parents  {}
                settled  #{}]
           (when-let [[[cap-u u] rest-pq] (pq/pop frontier)]
             (cond
               (= u to)
               (path/make-path (path/reconstruct-nodes parents from to) cap-u)

               (contains? settled u)
               (recur rest-pq caps parents settled)

               :else
               (let [settled' (conj settled u)
                     [pq' caps' parents']
                     (reduce-kv (fn [[q-acc cs ps] v w]
                                  (if (contains? settled' v)
                                    [q-acc cs ps]
                                    (let [new-cap (cap-min cap-u w)
                                          prev    (get cs v ::none)]
                                      (if (or (= ::none prev) (pos? (cap-cmp new-cap prev)))
                                        [(pq/push q-acc [new-cap v])
                                         (assoc cs v new-cap)
                                         (assoc ps v u)]
                                        [q-acc cs ps]))))
                                [rest-pq caps parents]
                                (get out u {}))]
                 (recur pq' caps' parents' settled'))))))))))
