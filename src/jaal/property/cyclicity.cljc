(ns jaal.property.cyclicity
  "Cycle detection and acyclicity checks for directed and undirected graphs.

   - Directed graphs: Kahn's topological sort / 3-color iterative DFS
   - Undirected graphs: iterative parent-tracking DFS"
  (:require [jaal.model :as model]
            [jaal.traversal.sort :as tsort]))

(defn- undirected-cyclic?
  [g]
  (let [out (:out-edges g)]
    (loop [remaining (keys (:nodes g))
           visited   #{}]
      (if-let [start (first remaining)]
        (if (contains? visited start)
          (recur (rest remaining) visited)
          (let [[found? vis']
                (loop [stack [[start ::none]]
                       vis   visited]
                  (if (empty? stack)
                    [false vis]
                    (let [[u parent] (peek stack)
                          rest-st    (pop stack)]
                      (if (contains? vis u)
                        (recur rest-st vis)
                        (let [vis1 (conj vis u)
                              [cyc? st']
                              (reduce (fn [[_ st] v]
                                        (cond
                                          (= v u)      (reduced [true st])
                                          (= v parent) [false st]
                                          (contains? vis1 v) (reduced [true st])
                                          :else        [false (conj st [v u])]))
                                      [false rest-st]
                                      (keys (get out u)))]
                          (if cyc?
                            [true vis1]
                            (recur st' vis1)))))))]
            (if found?
              true
              (recur (rest remaining) vis'))))
        false))))

(defn cyclic?
  "Returns `true` if `g` contains at least one cycle (including self-loops).

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (if (model/directed? g)
    (nil? (tsort/topological-sort g))
    (undirected-cyclic? g)))

(defn acyclic?
  "Returns `true` if `g` contains no cycles (logical complement of `cyclic?`).

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (not (cyclic? g)))
