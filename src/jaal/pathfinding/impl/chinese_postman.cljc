(ns ^:no-doc jaal.pathfinding.impl.chinese-postman
  "Chinese Postman Problem (Route Inspection Problem) for undirected graphs.

   Finds the shortest closed walk traversing every edge of an undirected graph
   at least once.

   Time complexity: O(k * (E + V log V) + k^2 * 2^k) where k is the number of
   odd-degree vertices."
  (:require [jaal.model :as model]
            [jaal.pathfinding.impl.dijkstra :as dijkstra]
            [jaal.pathfinding.path :as path]
            [jaal.traversal :as traversal]))

(defn- undirected-degree
  [g u]
  ;; Self-loops contribute 2 to undirected vertex degree in Eulerian theory.
  (let [nbrs (get (:out-edges g) u {})]
    (+ (count nbrs) (if (contains? nbrs u) 1 0))))

(defn- connected-ignoring-isolates?
  [g]
  (let [active (filter #(pos? (model/out-degree g %)) (keys (:nodes g)))]
    (if (empty? active)
      true
      (let [reached (set (traversal/bfs g (first active)))]
        (every? #(contains? reached %) active)))))

(defn- unique-undirected-edges
  [g]
  (loop [entries (seq (:out-edges g))
         seen    #{}
         acc     (transient [])]
    (if-let [[u nbrs] (first entries)]
      (let [[seen' acc']
            (reduce-kv (fn [[s a] v w]
                         (let [pair (hash-set u v)]
                           (if (contains? s pair)
                             [s a]
                             [(conj s pair) (conj! a [u v (if (nil? w) 1 w)])])))
                       [seen acc]
                       nbrs)]
        (recur (rest entries) seen' acc'))
      (persistent! acc))))

(defn- popcount
  [x]
  (loop [n   x
         cnt 0]
    (if (zero? n)
      cnt
      (recur (bit-and n (dec n)) (inc cnt)))))

(defn- first-set-bit
  [mask]
  (loop [m mask
         i 0]
    (if (= 1 (bit-and m 1))
      i
      (recur (unsigned-bit-shift-right m 1) (inc i)))))

(defn- min-weight-perfect-matching
  "Solves minimum-weight perfect matching on `n` (even) vertices via subset DP."
  [dist-map n]
  (let [full-mask (dec (bit-shift-left 1 n))
        [_ pairs]
        (reduce (fn [[costs prs] mask]
                  (if (odd? (popcount mask))
                    [costs prs]
                    (let [i (first-set-bit mask)
                          [best-cost best-j]
                          (reduce (fn [[bc bj] j]
                                    (if (zero? (bit-and mask (bit-shift-left 1 j)))
                                      [bc bj]
                                      (let [prev (bit-xor (bit-xor mask (bit-shift-left 1 i))
                                                          (bit-shift-left 1 j))
                                            c    (+ (get costs prev) (get dist-map [i j]))]
                                        (if (or (nil? bc) (< c bc))
                                          [c j]
                                          [bc bj]))))
                                  [nil nil]
                                  (range (inc i) n))]
                      [(assoc costs mask best-cost)
                       (assoc prs mask [i best-j])])))
                [{0 0} {}]
                (range 1 (inc full-mask)))]
    (loop [mask full-mask
           acc  []]
      (if (zero? mask)
        acc
        (let [[i j] (get pairs mask)
              prev  (bit-xor (bit-xor mask (bit-shift-left 1 i))
                             (bit-shift-left 1 j))]
          (recur prev (conj acc [i j])))))))

(defn- add-multi-edge
  [adj u v]
  (if (= u v)
    (update-in adj [u u] (fnil inc 0))
    (-> adj
        (update-in [u v] (fnil inc 0))
        (update-in [v u] (fnil inc 0)))))

(defn- consume-multi-edge
  [adj u v]
  (let [dec-entry (fn [m a b]
                    (let [cnt (dec (get-in m [a b]))]
                      (if (pos? cnt)
                        (assoc-in m [a b] cnt)
                        (let [inner (dissoc (get m a) b)]
                          (if (seq inner)
                            (assoc m a inner)
                            (dissoc m a))))))]
    (if (= u v)
      (dec-entry adj u u)
      (-> adj
          (dec-entry u v)
          (dec-entry v u)))))

(defn- hierholzer-circuit
  "Iterative Hierholzer's algorithm on an undirected multiplicity adjacency map
   `{u {v count}}`, starting from `start`."
  [adj start]
  (loop [stack   (list start)
         cur-adj adj
         circuit ()]
    (if-let [u (first stack)]
      (if-let [v (first (keys (get cur-adj u)))]
        (recur (conj stack v)
               (consume-multi-edge cur-adj u v)
               circuit)
        (recur (rest stack)
               cur-adj
               (conj circuit u)))
      (vec circuit))))

(defn chinese-postman
  "Solves the Chinese Postman Problem for an undirected graph `g` with
   non-negative edge weights.

   Returns `{:nodes [u1 ... u1], :weight total}` representing a minimum-weight
   closed walk covering every edge at least once, or `nil` if `g` is directed,
   empty, has no edges, or its non-isolated vertices are disconnected."
  [g]
  (when (and (model/undirected? g)
             (pos? (model/order g))
             (pos? (model/edge-count g))
             (connected-ignoring-isolates? g))
    (let [edges        (unique-undirected-edges g)
          orig-weight  (reduce + 0 (map #(nth % 2) edges))
          base-adj     (reduce (fn [acc [u v _]] (add-multi-edge acc u v)) {} edges)
          start-node   (ffirst edges)
          odd-vertices (filterv #(odd? (undirected-degree g %)) (keys (:nodes g)))]
      (if (empty? odd-vertices)
        (path/make-path (hierholzer-circuit base-adj start-node) orig-weight)
        (let [k          (count odd-vertices)
              dist-map   (reduce (fn [acc i]
                                   (let [u  (nth odd-vertices i)
                                         ds (dijkstra/single-source-distances g u)]
                                     (reduce (fn [m j]
                                               (if (= i j)
                                                 m
                                                 (assoc m [i j] (get ds (nth odd-vertices j)))))
                                             acc
                                             (range k))))
                                 {}
                                 (range k))
              matching   (min-weight-perfect-matching dist-map k)
              [aug-adj dup-weight]
              (reduce (fn [[adj w-acc] [i j]]
                        (let [u  (nth odd-vertices i)
                              v  (nth odd-vertices j)
                              sp (dijkstra/shortest-path g u v)
                              adj' (reduce (fn [a [x y]] (add-multi-edge a x y))
                                           adj
                                           (partition 2 1 (:nodes sp)))]
                          [adj' (+ w-acc (:weight sp))]))
                      [base-adj 0]
                      matching)]
          (path/make-path (hierholzer-circuit aug-adj start-node)
                          (+ orig-weight dup-weight)))))))
