(ns jaal.multi.eulerian
  "Eulerian path and circuit checks and edge-ID trail construction for
   `MultiGraph` using iterative Hierholzer's algorithm.

   Returns sequences of `edge-id`s so parallel edges between the same pair of
   vertices are unambiguously distinguished."
  (:require [jaal.internal.queue :as q]
            [jaal.multi.model :as m]))

(defn- weakly-connected-non-isolated?
  [mg]
  (let [non-iso (filterv #(pos? (m/degree mg %)) (m/nodes mg))]
    (if (<= (count non-iso) 1)
      true
      (let [start   (first non-iso)
            visited (loop [frontier (q/enqueue q/empty-queue start)
                           vis      #{start}]
                      (if-let [[u rest-q] (q/dequeue frontier)]
                        (let [nbrs    (concat (map :node (m/successors mg u))
                                              (when (m/directed? mg)
                                                (map :node (m/predecessors mg u))))
                              [q' v'] (reduce (fn [[qa va] nb]
                                                (if (contains? va nb)
                                                  [qa va]
                                                  [(q/enqueue qa nb) (conj va nb)]))
                                              [rest-q vis]
                                              nbrs)]
                          (recur q' v'))
                        vis))]
        (every? #(contains? visited %) non-iso)))))

(defn has-eulerian-circuit?
  "Returns `true` if `MultiGraph` `mg` contains an Eulerian circuit (a closed
   walk traversing every physical edge ID exactly once). Returns `false` for
   empty or edgeless multigraphs. O(V + E)."
  [mg]
  (if (or (zero? (m/order mg)) (zero? (m/edge-count mg)))
    false
    (and (if (m/undirected? mg)
           (every? #(even? (m/degree mg %)) (m/nodes mg))
           (every? #(= (m/in-degree mg %) (m/out-degree mg %)) (m/nodes mg)))
         (weakly-connected-non-isolated? mg))))

(defn has-eulerian-path?
  "Returns `true` if `MultiGraph` `mg` contains an Eulerian path traversing
   every physical edge ID exactly once. Returns `false` for empty or edgeless
   multigraphs. O(V + E)."
  [mg]
  (if (or (zero? (m/order mg)) (zero? (m/edge-count mg)))
    false
    (and (if (m/undirected? mg)
           (let [odd-cnt (count (filter #(odd? (m/degree mg %)) (m/nodes mg)))]
             (or (zero? odd-cnt) (= 2 odd-cnt)))
           (let [[starts ends ok?]
                 (reduce (fn [[s e ok] u]
                           (if-not ok
                             (reduced [s e false])
                             (let [diff (- (m/out-degree mg u) (m/in-degree mg u))]
                               (cond
                                 (zero? diff) [s e true]
                                 (= 1 diff)   [(inc s) e (<= s 0)]
                                 (= -1 diff)  [s (inc e) (<= e 0)]
                                 :else        (reduced [s e false])))))
                         [0 0 true]
                         (m/nodes mg))]
             (and ok? (= starts ends))))
         (weakly-connected-non-isolated? mg))))

(defn- hierholzer-edge-ids
  "Iterative stack-based Hierholzer's algorithm returning a vector of `edge-id`s
   in exact forward traversal order. O(V + E)."
  [mg start]
  (let [adj0 (reduce (fn [acc u]
                       (assoc acc u (mapv (juxt :node :edge-id) (m/successors mg u))))
                     {}
                     (m/nodes mg))]
    (loop [stack  [[start nil]]
           adj    adj0
           used-e #{}
           trail  ()]
      (if (empty? stack)
        (vec trail)
        (let [[u in-eid] (peek stack)
              nbrs       (get adj u [])
              [picked nbrs']
              (loop [ns nbrs]
                (if (empty? ns)
                  [nil []]
                  (let [[v eid] (peek ns)
                        ns'     (pop ns)]
                    (if (contains? used-e eid)
                      (recur ns')
                      [[v eid] ns']))))]
          (if-let [[v eid] picked]
            (recur (conj stack [v eid])
                   (assoc adj u nbrs')
                   (conj used-e eid)
                   trail)
            (recur (pop stack)
                   (assoc adj u nbrs')
                   used-e
                   (if (some? in-eid) (conj trail in-eid) trail))))))))

(defn- first-non-isolated
  [mg]
  (some (fn [u] (when (pos? (m/degree mg u)) u)) (m/nodes mg)))

(defn eulerian-circuit
  "Finds an Eulerian circuit in `MultiGraph` `mg` using iterative Hierholzer's
   algorithm. Returns a vector of `edge-id`s in traversal order, or `nil` if
   no Eulerian circuit exists. O(V + E)."
  [mg]
  (when (has-eulerian-circuit? mg)
    (hierholzer-edge-ids mg (first-non-isolated mg))))

(defn eulerian-path
  "Finds an Eulerian path in `MultiGraph` `mg` using iterative Hierholzer's
   algorithm. Returns a vector of `edge-id`s in traversal order, or `nil` if
   no Eulerian path exists. O(V + E)."
  [mg]
  (when (has-eulerian-path? mg)
    (let [start (if (m/undirected? mg)
                  (or (some (fn [u] (when (odd? (m/degree mg u)) u)) (m/nodes mg))
                      (first-non-isolated mg))
                  (or (some (fn [u]
                              (when (= 1 (- (m/out-degree mg u) (m/in-degree mg u))) u))
                            (m/nodes mg))
                      (first-non-isolated mg)))]
      (hierholzer-edge-ids mg start))))
