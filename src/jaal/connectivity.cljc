(ns jaal.connectivity
  "Connectivity and component algorithms:
   - `connected-components` & `weakly-connected-components`
   - `strongly-connected-components` (`tarjan` & `kosaraju`)
   - `bridges`, `articulation-points` & `bridges-and-articulation-points`
   - `k-core`, `core-numbers`, `degeneracy`, `shell-decomposition`
   - `reachability-counts` & `reachability-counts-estimate`"
  (:require [jaal.connectivity.analysis :as analysis]
            [jaal.connectivity.k-core :as k-core-ns]
            [jaal.connectivity.reachability :as reachability]
            [jaal.connectivity.scc :as scc]
            [jaal.internal.queue :as q]
            [jaal.model :as model]))

(defn- bfs-components
  [g neighbor-fn]
  (loop [remaining (keys (:nodes g))
         visited   #{}
         comps     (transient [])]
    (if-let [start (first remaining)]
      (if (contains? visited start)
        (recur (rest remaining) visited comps)
        (let [[vis' comp]
              (loop [frontier (q/enqueue q/empty-queue start)
                     vis      (conj visited start)
                     c        (transient [])]
                (if-let [[u rest-q] (q/dequeue frontier)]
                  (let [[q' v'] (reduce (fn [[q-acc v-acc] nxt]
                                          (if (contains? v-acc nxt)
                                            [q-acc v-acc]
                                            [(q/enqueue q-acc nxt) (conj v-acc nxt)]))
                                        [rest-q vis]
                                        (neighbor-fn u))]
                    (recur q' v' (conj! c u)))
                  [vis (persistent! c)]))]
          (recur (rest remaining) vis' (conj! comps comp))))
      (persistent! comps))))

(defn connected-components
  "Finds all connected components of `g` (following outgoing/undirected edges).
   For undirected graphs, returns exact connected components. For directed
   graphs, see `weakly-connected-components` or `strongly-connected-components`.

   Returns a vector of component vectors. Time complexity: O(V + E)."
  [g]
  (bfs-components g #(model/neighbor-ids g %)))

(defn weakly-connected-components
  "Finds all weakly connected components of `g` (ignoring edge direction).
   Returns a vector of component vectors. Time complexity: O(V + E)."
  [g]
  (bfs-components g #(model/neighbor-ids g %)))

(defn connected?
  "Returns true if `g` is empty or has a single (weakly) connected component."
  [g]
  (<= (count (weakly-connected-components g)) 1))

;; Re-exports
(def strongly-connected-components scc/strongly-connected-components)
(def tarjan scc/tarjan)
(def kosaraju scc/kosaraju)

(def bridges-and-articulation-points analysis/bridges-and-articulation-points)
(def bridges analysis/bridges)
(def articulation-points analysis/articulation-points)

(def k-core k-core-ns/k-core)
(def core-numbers k-core-ns/core-numbers)
(def degeneracy k-core-ns/degeneracy)
(def shell-decomposition k-core-ns/shell-decomposition)

(def reachability-counts reachability/counts)
(def reachability-counts-estimate reachability/counts-estimate)
