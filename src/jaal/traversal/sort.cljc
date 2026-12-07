(ns jaal.traversal.sort
  "Topological sorting algorithms for directed acyclic graphs (DAGs).

   - `topological-sort`: Kahn's algorithm in O(V + E) time.
   - `lexicographical-topological-sort`: Deterministic min-order Kahn's
     algorithm using a priority queue in O((V + E) log V) time."
  (:require [jaal.internal.pairing-heap :as pq]
            [jaal.internal.queue :as q]
            [jaal.model :as model]))

(defn- ensure-directed!
  [g fn-name]
  (when-not (model/directed? g)
    (throw (ex-info (str fn-name " expects a directed graph")
                    {:kind (:kind g)}))))

(defn- initial-in-degrees
  [g]
  (let [in-edges (:in-edges g)]
    (reduce (fn [acc id]
              (assoc acc id (count (get in-edges id))))
            {}
            (keys (:nodes g)))))

(defn topological-sort
  "Performs a topological sort on directed graph `g` using Kahn's algorithm.

   Returns a vector of all node IDs such that for every directed edge `u -> v`,
   `u` appears before `v`. Returns `[]` for an empty directed graph, or `nil`
   if `g` contains a cycle.

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (ensure-directed! g "topological-sort")
  (let [out-edges   (:out-edges g)
        total-count (model/order g)
        in-degrees  (initial-in-degrees g)
        init-q      (reduce (fn [acc [id deg]]
                              (if (zero? deg) (q/enqueue acc id) acc))
                            q/empty-queue
                            in-degrees)]
    (loop [frontier init-q
           degrees  in-degrees
           result   (transient [])]
      (if-let [[u rest-q] (q/dequeue frontier)]
        (let [[next-q next-deg]
              (reduce (fn [[q-acc deg-acc] v]
                        (let [d        (dec (get deg-acc v))
                              deg-acc' (assoc deg-acc v d)]
                          (if (zero? d)
                            [(q/enqueue q-acc v) deg-acc']
                            [q-acc deg-acc'])))
                      [rest-q degrees]
                      (keys (get out-edges u)))]
          (recur next-q next-deg (conj! result u)))
        (let [ordered (persistent! result)]
          (when (= (count ordered) total-count)
            ordered))))))

(defn lexicographical-topological-sort
  "Performs a deterministic lexicographically smallest topological sort on
   directed graph `g` using Kahn's algorithm backed by a priority queue.

   Compares available zero-in-degree nodes by their node data using `compare-fn`
   (defaults to `clojure.core/compare`), breaking ties by node ID via `compare`.
   `compare-fn` should follow the standard Clojure 3-way comparator contract
   (negative if `a < b`, zero if equal, positive if `a > b`).

   Returns a vector of all node IDs in lexicographical topological order, `[]`
   for an empty directed graph, or `nil` if `g` contains a cycle.

   Time complexity: O((V + E) log V). Space complexity: O(V)."
  ([g]
   (lexicographical-topological-sort g compare))
  ([g compare-fn]
   (ensure-directed! g "lexicographical-topological-sort")
   (when-not (ifn? compare-fn)
     (throw (ex-info "compare-fn must be a 2-arity comparator function"
                     {:compare-fn compare-fn})))
   (let [out-edges   (:out-edges g)
         node-map    (:nodes g)
         total-count (model/order g)
         in-degrees  (initial-in-degrees g)
         heap-cmp    (fn [[data-a id-a] [data-b id-b]]
                       (let [c (compare-fn data-a data-b)]
                         (or (neg? c)
                             (and (zero? c) (<= (compare id-a id-b) 0)))))
         init-pq     (reduce (fn [acc [id deg]]
                               (if (zero? deg)
                                 (pq/push acc [(get node-map id) id])
                                 acc))
                             (pq/heap heap-cmp)
                             in-degrees)]
     (loop [frontier init-pq
            degrees  in-degrees
            result   (transient [])]
       (if-let [[[_ u] rest-pq] (pq/pop frontier)]
         (let [[next-pq next-deg]
               (reduce (fn [[pq-acc deg-acc] v]
                         (let [d        (dec (get deg-acc v))
                               deg-acc' (assoc deg-acc v d)]
                           (if (zero? d)
                             [(pq/push pq-acc [(get node-map v) v]) deg-acc']
                             [pq-acc deg-acc'])))
                       [rest-pq degrees]
                       (keys (get out-edges u)))]
           (recur next-pq next-deg (conj! result u)))
         (let [ordered (persistent! result)]
           (when (= (count ordered) total-count)
             ordered)))))))
