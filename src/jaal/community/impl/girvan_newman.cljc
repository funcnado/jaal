(ns ^:no-doc jaal.community.impl.girvan-newman
  "Girvan-Newman divisive hierarchical community detection via iterative
   highest edge-betweenness removal (Girvan & Newman 2002)."
  (:require [jaal.centrality :as centrality]
            [jaal.community.metrics :as metrics]
            [jaal.connectivity :as conn]
            [jaal.model :as model]))

(defn- components->partition
  [g]
  (let [comps (if (model/undirected? g)
                (conn/connected-components g)
                (conn/weakly-connected-components g))
        asgn  (reduce-kv (fn [m cid comp]
                           (reduce (fn [a u] (assoc a u cid)) m comp))
                         {}
                         (vec comps))]
    (metrics/normalize-partition asgn)))

(defn- remove-edge-key
  [g dir? ek]
  (if dir?
    (let [[u v] ek] (model/remove-edge g u v))
    (let [vs (vec ek)]
      (if (= 1 (count vs))
        (model/remove-edge g (first vs) (first vs))
        (model/remove-edge g (first vs) (second vs))))))

(defn detect-hierarchical
  "Runs divisive Girvan-Newman edge-betweenness removal, recording a partition
   snapshot each time the number of connected components increases.

   `opts` (optional map):
   - `:target-communities` — optional early-stop community count

   Returns `{:levels [coarsest ... finest]}`."
  ([g] (detect-hierarchical g {}))
  ([g opts]
   (let [n      (model/order g)
         target (:target-communities opts)
         dir?   (model/directed? g)]
     (if (zero? n)
       {:levels [(metrics/normalize-partition {})]}
       (let [p0 (components->partition g)]
         (loop [cur-g  g
                levels [p0]
                cur-k  (:num-communities p0)]
           (if (or (zero? (model/edge-count cur-g))
                   (and (some? target) (>= cur-k target)))
             {:levels levels}
             (let [eb      (centrality/edge-betweenness cur-g)
                   max-eb  (reduce max (vals eb))
                   ;; Remove all edges tied for maximum edge betweenness
                   to-drop (keep (fn [[ek v]] (when (>= v (- max-eb 1e-12)) ek)) eb)
                   g'      (reduce (fn [acc ek] (remove-edge-key acc dir? ek)) cur-g to-drop)
                   p'      (components->partition g')
                   k'      (:num-communities p')]
               (if (> k' cur-k)
                 (recur g' (conj levels p') k')
                 (recur g' levels cur-k))))))))))

(defn detect
  "Detects communities using the Girvan-Newman algorithm.

   `opts` (optional map):
   - `:target-communities` — optional desired number of communities; when omitted,
                             selects the dendrogram level maximizing modularity
                             on the original graph `g`

   Returns `{:assignments {node cid}, :communities {cid #{nodes}}, :num-communities k}`."
  ([g] (detect g {}))
  ([g opts]
   (let [levels (:levels (detect-hierarchical g opts))
         target (:target-communities opts)]
     (if (some? target)
       (or (some #(when (>= (:num-communities %) target) %) levels)
           (peek levels))
       (first
        (reduce (fn [[best best-q :as acc] lvl]
                  (let [q (metrics/modularity g lvl)]
                    (if (or (nil? best) (> q best-q)) [lvl q] acc)))
                [nil nil]
                levels))))))
