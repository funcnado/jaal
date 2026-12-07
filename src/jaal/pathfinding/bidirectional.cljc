(ns jaal.pathfinding.bidirectional
  "Bidirectional BFS (unweighted) and Bidirectional Dijkstra (weighted)
   meet-in-the-middle shortest path algorithms.

   Leverages Jaal's dual adjacency maps (`out-edges` + `in-edges`) for
   backward expansion without transposing the graph."
  (:require [jaal.internal.pairing-heap :as pq]
            [jaal.internal.queue :as q]
            [jaal.model :as model]
            [jaal.pathfinding.path :as path]))

(defn- stitch-paths
  [fwd-parents bwd-parents from meet to]
  (let [left  (path/reconstruct-nodes fwd-parents from meet)
        right (loop [curr meet
                     acc  []]
                (if (= curr to)
                  acc
                  (let [nxt (get bwd-parents curr)]
                    (recur nxt (conj acc nxt)))))]
    (into left right)))

(defn- expand-bfs-level
  [adj frontier visited parents other-visited]
  (loop [rem     frontier
         next-q  q/empty-queue
         vis     visited
         pars    parents
         meeting nil]
    (if-let [[u rest-q] (q/dequeue rem)]
      (let [[nq v' p' m']
            (reduce (fn [[q-acc vis-acc par-acc hit] nxt]
                      (if (some? hit)
                        (reduced [q-acc vis-acc par-acc hit])
                        (if (contains? vis-acc nxt)
                          [q-acc vis-acc par-acc nil]
                          (let [vis' (conj vis-acc nxt)
                                par' (assoc par-acc nxt u)]
                            (if (contains? other-visited nxt)
                              (reduced [q-acc vis' par' nxt])
                              [(q/enqueue q-acc nxt) vis' par' nil])))))
                    [next-q vis pars meeting]
                    (keys (get adj u)))]
        (if (some? m')
          [nq v' p' m']
          (recur rest-q nq v' p' nil)))
      [next-q vis pars nil])))

(defn shortest-path-unweighted
  "Finds the shortest unweighted path from `from` to `to` using bidirectional BFS.
   Returns `{:nodes [from ... to], :weight hop-count}`, or `nil` if unreachable."
  [g from to]
  (when (and (model/has-node? g from) (model/has-node? g to))
    (if (= from to)
      (path/make-path [from] 0)
      (let [out (:out-edges g)
            in  (:in-edges g)]
        (loop [fwd-q   (q/enqueue q/empty-queue from)
               bwd-q   (q/enqueue q/empty-queue to)
               fwd-vis #{from}
               bwd-vis #{to}
               fwd-par {}
               bwd-par {}]
          (when (and (not (q/empty? fwd-q)) (not (q/empty? bwd-q)))
            (if (<= (q/size fwd-q) (q/size bwd-q))
              (let [[fq' fv' fp' meet] (expand-bfs-level out fwd-q fwd-vis fwd-par bwd-vis)]
                (if (some? meet)
                  (let [nodes (stitch-paths fp' bwd-par from meet to)]
                    (path/make-path nodes (dec (count nodes))))
                  (recur fq' bwd-q fv' bwd-vis fp' bwd-par)))
              (let [[bq' bv' bp' meet] (expand-bfs-level in bwd-q bwd-vis bwd-par fwd-vis)]
                (if (some? meet)
                  (let [nodes (stitch-paths fwd-par bp' from meet to)]
                    (path/make-path nodes (dec (count nodes))))
                  (recur fwd-q bq' fwd-vis bv' fwd-par bp'))))))))))

(defn shortest-path
  "Finds the shortest weighted path from `from` to `to` using bidirectional
   Dijkstra (non-negative weights).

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
               in     (:in-edges g)
               pq-cmp (fn [[d1 _] [d2 _]] (<= (cmp d1 d2) 0))
               relax  (fn [adj u d-u rest-pq dists parents settled other-dists best-dist best-meet]
                        (reduce-kv
                         (fn [[q-acc ds ps bd bm] v w]
                           (let [cand (add d-u w)
                                 [q' ds' ps']
                                 (if (contains? settled v)
                                   [q-acc ds ps]
                                   (let [prev (get ds v ::inf)]
                                     (if (or (= ::inf prev) (neg? (cmp cand prev)))
                                       [(pq/push q-acc [cand v])
                                        (assoc ds v cand)
                                        (assoc ps v u)]
                                       [q-acc ds ps])))
                                 other-d (get other-dists v ::inf)]
                             (if (= ::inf other-d)
                               [q' ds' ps' bd bm]
                               (let [best-v (get ds' v)
                                     total  (add best-v other-d)]
                                 (if (or (= ::inf bd) (neg? (cmp total bd)))
                                   [q' ds' ps' total v]
                                   [q' ds' ps' bd bm])))))
                         [rest-pq dists parents best-dist best-meet]
                         (get adj u {})))]
           (loop [fwd-pq  (pq/push (pq/heap pq-cmp) [zero from])
                  bwd-pq  (pq/push (pq/heap pq-cmp) [zero to])
                  fwd-d   {from zero}
                  bwd-d   {to zero}
                  fwd-p   {}
                  bwd-p   {}
                  fwd-set #{}
                  bwd-set #{}
                  best-d  ::inf
                  best-m  nil]
             (if (or (pq/empty? fwd-pq) (pq/empty? bwd-pq))
               (when (not= ::inf best-d)
                 (path/make-path (stitch-paths fwd-p bwd-p from best-m to) best-d))
               (let [[min-f _] (pq/peek fwd-pq)
                     [min-b _] (pq/peek bwd-pq)]
                 (if (and (not= ::inf best-d)
                          (>= (cmp (add min-f min-b) best-d) 0))
                   (path/make-path (stitch-paths fwd-p bwd-p from best-m to) best-d)
                   (if (<= (cmp min-f min-b) 0)
                     (let [[[d-u u] rest-f] (pq/pop fwd-pq)]
                       (if (contains? fwd-set u)
                         (recur rest-f bwd-pq fwd-d bwd-d fwd-p bwd-p fwd-set bwd-set best-d best-m)
                         (let [fwd-set' (conj fwd-set u)
                               [bd0 bm0] (let [od (get bwd-d u ::inf)]
                                           (if (and (not= ::inf od)
                                                    (or (= ::inf best-d)
                                                        (neg? (cmp (add d-u od) best-d))))
                                             [(add d-u od) u]
                                             [best-d best-m]))
                               [fq' fd' fp' bd' bm']
                               (relax out u d-u rest-f fwd-d fwd-p fwd-set' bwd-d bd0 bm0)]
                           (recur fq' bwd-pq fd' bwd-d fp' bwd-p fwd-set' bwd-set bd' bm'))))
                     (let [[[d-u u] rest-b] (pq/pop bwd-pq)]
                       (if (contains? bwd-set u)
                         (recur fwd-pq rest-b fwd-d bwd-d fwd-p bwd-p fwd-set bwd-set best-d best-m)
                         (let [bwd-set' (conj bwd-set u)
                               [bd0 bm0] (let [od (get fwd-d u ::inf)]
                                           (if (and (not= ::inf od)
                                                    (or (= ::inf best-d)
                                                        (neg? (cmp (add d-u od) best-d))))
                                             [(add d-u od) u]
                                             [best-d best-m]))
                               [bq' bd-map bp' bd' bm']
                               (relax in u d-u rest-b bwd-d bwd-p bwd-set' fwd-d bd0 bm0)]
                           (recur fwd-pq bq' fwd-d bd-map fwd-p bp' fwd-set bwd-set' bd' bm')))))))))))))))
