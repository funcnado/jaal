(ns ^:no-doc jaal.pathfinding.impl.a-star
  "A* heuristic-guided shortest path algorithm for materialized and implicit
   graphs with non-negative edge weights.

   Time complexity: O((V + E) log V) with an admissible heuristic.
   Space complexity: O(V)."
  (:require [jaal.internal.pairing-heap :as pq]
            [jaal.model :as model]
            [jaal.pathfinding.path :as path]))

(defn implicit-shortest-path
  "Finds a shortest path in an implicit weighted graph using A*.

   - `from`: starting state
   - `successors-fn`: `(fn [state])` returning a sequence of `[next-state weight]` pairs
   - `goal-pred`: `(fn [state])` returning truthy on goal states
   - `heuristic-fn`: `(fn [state])` estimating remaining cost to goal
   - `opts` (optional map):
       - `:zero`    — weight identity (default `0`)
       - `:add`     — weight addition fn (default `+`)
       - `:compare` — 3-way weight comparator (default `compare`)
       - `:key-fn`  — state deduplication key fn (default `identity`)

   Returns `{:nodes [from ... goal], :weight total-cost}`, or `nil` if unreachable."
  ([from successors-fn goal-pred heuristic-fn]
   (implicit-shortest-path from successors-fn goal-pred heuristic-fn {}))
  ([from successors-fn goal-pred heuristic-fn opts]
   (let [zero    (get opts :zero 0)
         add     (get opts :add +)
         cmp     (get opts :compare compare)
         key-fn  (get opts :key-fn identity)
         pq-cmp  (fn [[f1 _] [f2 _]] (<= (cmp f1 f2) 0))
         start-k (key-fn from)
         init-f  (add zero (heuristic-fn from))]
     (loop [frontier (pq/push (pq/heap pq-cmp) [init-f [zero from]])
            g-scores {start-k zero}
            parents  {}
            settled  #{}]
       (when-let [[[_ [g-curr curr]] rest-pq] (pq/pop frontier)]
         (let [k (key-fn curr)]
           (cond
             (goal-pred curr)
             (let [nodes (loop [c   curr
                                acc (list curr)]
                           (let [ck (key-fn c)]
                             (if (contains? parents ck)
                               (let [p (get parents ck)]
                                 (recur p (conj acc p)))
                               (vec acc))))]
               (path/make-path nodes g-curr))

             (contains? settled k)
             (recur rest-pq g-scores parents settled)

             :else
             (let [settled' (conj settled k)
                   [pq' g' p']
                   (reduce (fn [[q-acc gs ps] [nxt w]]
                             (let [nk (key-fn nxt)]
                               (if (contains? settled' nk)
                                 [q-acc gs ps]
                                 (let [tentative (add g-curr w)
                                       prev      (get gs nk ::inf)]
                                   (if (or (= ::inf prev) (neg? (cmp tentative prev)))
                                     (let [f-score (add tentative (heuristic-fn nxt))]
                                       [(pq/push q-acc [f-score [tentative nxt]])
                                        (assoc gs nk tentative)
                                        (assoc ps nk curr)])
                                     [q-acc gs ps])))))
                           [rest-pq g-scores parents]
                           (successors-fn curr))]
               (recur pq' g' p' settled')))))))))

(defn shortest-path
  "Finds the shortest path from `from` to `to` in graph `g` using A* with
   `heuristic-fn` of `(fn [node target])` (or 1-arity via `opts` when delegating).

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:nodes [from ... to], :weight total}`, or `nil` if unreachable or
   if either endpoint is not in `g`."
  ([g from to heuristic-fn]
   (shortest-path g from to heuristic-fn {}))
  ([g from to heuristic-fn opts]
   (when (and (model/has-node? g from) (model/has-node? g to))
     (let [out (:out-edges g)]
       (implicit-shortest-path from
                               #(seq (get out %))
                               #(= % to)
                               #(heuristic-fn % to)
                               opts)))))
