(ns jaal.connectivity.analysis
  "Tarjan's low-link algorithm for finding bridges (cut edges) and
   articulation points (cut vertices) in undirected graphs.

   Implemented iteratively for O(V + E) time and stack safety on deep graphs."
  (:require [jaal.model :as model]))

(defn bridges-and-articulation-points
  "Finds all bridges (cut edges) and articulation points (cut vertices) in
   undirected graph `g` using iterative Tarjan DFS.

   Returns `{:bridges [[u v] ...], :articulation-points #{...}}`.
   Throws if `g` is directed.

   Time complexity: O(V + E). Space complexity: O(V)."
  [g]
  (when-not (model/undirected? g)
    (throw (ex-info "bridges-and-articulation-points expects an undirected graph"
                    {:kind (:kind g)})))
  (let [out (:out-edges g)]
    (loop [remaining (keys (:nodes g))
           timer     0
           disc      {}
           low       {}
           bridges   (transient [])
           ap-set    #{}]
      (if-let [root (first remaining)]
        (if (contains? disc root)
          (recur (rest remaining) timer disc low bridges ap-set)
          ;; Frame: [u parent nbrs-seq child-count]
          (let [root-nbrs (seq (remove #(= % root) (keys (get out root))))
                [tm ds lw brs aps]
                (loop [call-stk (list [root ::no-parent root-nbrs 0])
                       tm       (inc timer)
                       ds       (assoc disc root timer)
                       lw       (assoc low root timer)
                       brs      bridges
                       aps      ap-set]
                  (if-let [[u par nbrs children] (first call-stk)]
                    (if-let [v (first nbrs)]
                      (let [rest-nbrs (next nbrs)]
                        (cond
                          (= v par)
                          (recur (conj (rest call-stk) [u par rest-nbrs children])
                                 tm ds lw brs aps)

                          (not (contains? ds v))
                          (let [v-nbrs (seq (remove #(= % v) (keys (get out v))))]
                            (recur (-> (rest call-stk)
                                       (conj [u par rest-nbrs (inc children)])
                                       (conj [v u v-nbrs 0]))
                                   (inc tm)
                                   (assoc ds v tm)
                                   (assoc lw v tm)
                                   brs
                                   aps))

                          :else
                          (recur (conj (rest call-stk) [u par rest-nbrs children])
                                 tm ds
                                 (assoc lw u (min (get lw u) (get ds v)))
                                 brs aps)))
                      ;; Finished exploring u: propagate low[u] to parent and check bridge/AP
                      (let [rest-call (rest call-stk)]
                        (if (= par ::no-parent)
                          (let [aps' (if (>= children 2) (conj aps u) aps)]
                            (recur rest-call tm ds lw brs aps'))
                          (let [low-u       (get lw u)
                                disc-par    (get ds par)
                                lw'         (assoc lw par (min (get lw par) low-u))
                                brs'        (if (> low-u disc-par) (conj! brs [par u]) brs)
                                ;; Only mark non-root parent as AP here; root handled when root pops
                                par-is-root (= par root)
                                aps'        (if (and (not par-is-root) (>= low-u disc-par))
                                              (conj aps par)
                                              aps)]
                            (recur rest-call tm ds lw' brs' aps')))))
                    [tm ds lw brs aps]))]
            (recur (rest remaining) tm ds lw brs aps)))
        {:bridges             (persistent! bridges)
         :articulation-points ap-set}))))

(defn bridges
  "Returns a vector of bridge edges `[u v]` in undirected graph `g`."
  [g]
  (:bridges (bridges-and-articulation-points g)))

(defn articulation-points
  "Returns a set of articulation points (cut vertices) in undirected graph `g`."
  [g]
  (:articulation-points (bridges-and-articulation-points g)))
