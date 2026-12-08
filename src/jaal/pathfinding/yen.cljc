(ns jaal.pathfinding.yen
  "Yen's algorithm for finding the K shortest loopless paths between two nodes
   in a graph with non-negative edge weights.

   Time complexity: O(k * V * (E + V log V)). Space complexity: O(k * V)."
  (:require [jaal.internal.pairing-heap :as pq]
            [jaal.model :as model]
            [jaal.pathfinding.impl.dijkstra :as dijkstra]
            [jaal.pathfinding.path :as path]))

(defn- remove-nodes-and-edges
  [g nodes-to-remove edges-to-remove]
  (let [g1 (reduce model/remove-node g nodes-to-remove)]
    (reduce (fn [acc [u v]] (model/remove-edge acc u v))
            g1
            edges-to-remove)))

(defn- prefix-weight
  [g root-nodes zero add]
  (reduce (fn [acc [u v]]
            (add acc (model/edge-data g u v)))
          zero
          (partition 2 1 root-nodes)))

(defn k-shortest-paths
  "Finds up to `k` shortest loopless paths from `from` to `to` in `g` using
   Yen's algorithm (non-negative edge weights).

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns a vector of path maps `[{:nodes [...], :weight w} ...]` ordered by
   non-decreasing weight (empty vector if unreachable)."
  ([g from to k]
   (k-shortest-paths g from to k {}))
  ([g from to k opts]
   (when-not (and (integer? k) (>= k 1))
     (throw (ex-info (str "k must be a positive integer, got: " (pr-str k))
                     {:k k})))
   (let [zero   (get opts :zero 0)
         add    (get opts :add +)
         cmp    (get opts :compare compare)
         pq-cmp (fn [p1 p2]
                  (let [c (cmp (:weight p1) (:weight p2))]
                    (or (neg? c)
                        (and (zero? c) (<= (count (:nodes p1)) (count (:nodes p2)))))))]
     (if-let [first-path (dijkstra/shortest-path g from to opts)]
       (loop [found      [first-path]
              candidates (pq/heap pq-cmp)
              cand-seen  #{(:nodes first-path)}]
         (if (>= (count found) k)
           found
           (let [prev-nodes (:nodes (peek found))
                 prev-len   (count prev-nodes)
                 [cands' seen']
                 (loop [i  0
                        cs candidates
                        sn cand-seen]
                   (if (< i (dec prev-len))
                     (let [spur-node  (nth prev-nodes i)
                           root-nodes (subvec prev-nodes 0 (inc i))
                           ;; Edges to disable: next hop of any accepted path sharing root-nodes
                           bad-edges  (keep (fn [p]
                                              (let [pns (:nodes p)]
                                                (when (and (> (count pns) (inc i))
                                                           (= root-nodes (subvec pns 0 (inc i))))
                                                  [(nth pns i) (nth pns (inc i))])))
                                            found)
                           ;; Nodes to disable: root-nodes except spur-node (loopless)
                           bad-nodes  (subvec root-nodes 0 i)
                           spur-graph (remove-nodes-and-edges g bad-nodes bad-edges)]
                       (if-let [spur-path (dijkstra/shortest-path spur-graph spur-node to opts)]
                         (let [total-nodes (into root-nodes (subvec (:nodes spur-path) 1))]
                           (if (contains? sn total-nodes)
                             (recur (inc i) cs sn)
                             (let [root-w     (prefix-weight g root-nodes zero add)
                                   total-path (path/make-path total-nodes
                                                              (add root-w (:weight spur-path)))]
                               (recur (inc i)
                                      (pq/push cs total-path)
                                      (conj sn total-nodes)))))
                         (recur (inc i) cs sn)))
                     [cs sn]))]
             (if-let [[next-best rest-cands] (pq/pop cands')]
               (recur (conj found next-best) rest-cands seen')
               found))))
       []))))
