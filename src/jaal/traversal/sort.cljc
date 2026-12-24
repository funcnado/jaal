(ns jaal.traversal.sort
  "Topological sorting algorithms for directed acyclic graphs (DAGs).

   - `topological-sort`: Kahn's algorithm in O(V + E) time.
   - `lexicographical-topological-sort`: Deterministic min-order Kahn's
     algorithm using a priority queue in O((V + E) log V) time."
  (:require [jaal.csr :as csr]
            [jaal.internal.pairing-heap :as pq]
            [jaal.internal.queue :as q]
            [jaal.model :as model]))

(defn- ensure-directed!
  [g fn-name]
  (when-not (if (csr/csr? g) (csr/directed? g) (model/directed? g))
    (throw (ex-info (str fn-name " expects a directed graph")
                    {:kind (:kind g)}))))

(defn- csr-topological-sort
  [g]
  (let [n  (long (:n g))
        ns (:nodes g)
        #?(:clj ^ints out-off :cljs out-off) (:out-offsets g)
        #?(:clj ^ints out-tgt :cljs out-tgt) (:out-targets g)
        #?(:clj ^ints in-deg :cljs in-deg)   (csr/make-ints n)
        #?(:clj ^ints q-arr :cljs q-arr)     (csr/make-ints n)]
    (if (csr/bidirectional? g)
      (let [#?(:clj ^ints in-off :cljs in-off) (:in-offsets g)]
        (loop [i 0]
          (when (< i n)
            (aset in-deg i (int (- (aget in-off (inc i)) (aget in-off i))))
            (recur (inc i)))))
      (let [m (alength out-tgt)]
        (loop [k 0]
          (when (< k m)
            (let [v (aget out-tgt k)]
              (aset in-deg v (int (inc (aget in-deg v)))))
            (recur (inc k))))))
    (let [init-tail (loop [i 0 t 0]
                      (if (< i n)
                        (if (zero? (aget in-deg i))
                          (do (aset q-arr t (int i)) (recur (inc i) (inc t)))
                          (recur (inc i) t))
                        t))
          cnt (loop [head 0 tail init-tail]
                (if (< head tail)
                  (let [u  (aget q-arr head)
                        lo (aget out-off u)
                        hi (aget out-off (inc u))
                        tail' (loop [k lo t tail]
                                (if (< k hi)
                                  (let [v (aget out-tgt k)
                                        d (dec (aget in-deg v))]
                                    (aset in-deg v (int d))
                                    (if (zero? d)
                                      (do (aset q-arr t v) (recur (inc k) (inc t)))
                                      (recur (inc k) t)))
                                  t))]
                    (recur (inc head) tail'))
                  tail))]
      (when (= cnt n)
        (if (some? ns)
          (loop [i 0 acc (transient [])]
            (if (< i n)
              (recur (inc i) (conj! acc (nth ns (aget q-arr i))))
              (persistent! acc)))
          (loop [i 0 acc (transient [])]
            (if (< i n)
              (recur (inc i) (conj! acc (aget q-arr i)))
              (persistent! acc))))))))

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
  (if (csr/csr? g)
    (csr-topological-sort g)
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
              ordered)))))))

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
   (let [g           (if (csr/csr? g) (csr/to-graph g) g)
         out-edges   (:out-edges g)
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
