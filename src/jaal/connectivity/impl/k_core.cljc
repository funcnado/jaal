(ns ^:no-doc jaal.connectivity.impl.k-core
  "K-Core decomposition (Batagelj-Zaveršnik algorithm) for undirected graphs.

   Time complexity: O(V + E). Space complexity: O(V)."
  (:require [jaal.model :as model]
            [jaal.transform :as tx]))

(defn- ensure-undirected!
  [g fn-name]
  (when-not (model/undirected? g)
    (throw (ex-info (str fn-name " expects an undirected graph")
                    {:kind (:kind g)}))))

(defn- simple-degree
  [out u]
  (let [nbrs (get out u)]
    (if (contains? nbrs u)
      (dec (count nbrs))
      (count nbrs))))

(defn core-numbers
  "Computes the core number of every vertex in undirected graph `g` using
   Batagelj-Zaveršnik O(V + E) bucket peeling.

   Self-loops are ignored for neighbor degree counts.
   Returns `{node-id core-number}`. Throws if `g` is directed."
  [g]
  (ensure-undirected! g "core-numbers")
  (let [nodes (keys (:nodes g))]
    (if (empty? nodes)
      {}
      (let [out     (:out-edges g)
            init-d  (reduce (fn [m u] (assoc m u (simple-degree out u))) {} nodes)
            max-deg (reduce max 0 (vals init-d))
            buckets (reduce-kv (fn [bs u d]
                                 (update bs d conj u))
                               (vec (repeat (inc max-deg) #{}))
                               init-d)]
        (loop [d       0
               bs      buckets
               degs    init-d
               removed #{}
               cores   {}]
          (cond
            (> d max-deg)
            cores

            (empty? (nth bs d))
            (recur (inc d) bs degs removed cores)

            :else
            (let [u        (first (nth bs d))
                  bs0      (assoc bs d (disj (nth bs d) u))
                  removed' (conj removed u)
                  cores'   (assoc cores u d)
                  [bs' degs']
                  (reduce (fn [[b-acc d-acc] v]
                            (if (or (= v u) (contains? removed' v))
                              [b-acc d-acc]
                              (let [dv (get d-acc v)]
                                (if (> dv d)
                                  (let [dv' (dec dv)]
                                    [(-> b-acc
                                         (update dv disj v)
                                         (update dv' conj v))
                                     (assoc d-acc v dv')])
                                  [b-acc d-acc]))))
                          [bs0 degs]
                          (keys (get out u)))]
              (recur d bs' degs' removed' cores'))))))))

(defn k-core
  "Extracts the `k`-core induced subgraph of undirected graph `g`: the maximal
   subgraph in which every vertex has degree at least `k`.

   Throws if `g` is directed or `k` is not a non-negative integer."
  [g k]
  (ensure-undirected! g "k-core")
  (when-not (and (integer? k) (>= k 0))
    (throw (ex-info (str "k must be a non-negative integer, got: " (pr-str k))
                    {:k k})))
  (let [cores (core-numbers g)
        kept  (keep (fn [[u c]] (when (>= c k) u)) cores)]
    (tx/subgraph g kept)))

(defn degeneracy
  "Returns the degeneracy of undirected graph `g` (the maximum core number,
   or `0` for an empty graph)."
  [g]
  (ensure-undirected! g "degeneracy")
  (let [cores (core-numbers g)]
    (if (empty? cores)
      0
      (reduce max 0 (vals cores)))))

(defn shell-decomposition
  "Groups vertices of undirected graph `g` by their exact core number (k-shells).
   Returns `{k #{node-ids...}}`."
  [g]
  (ensure-undirected! g "shell-decomposition")
  (reduce-kv (fn [acc u k]
               (update acc k (fnil conj #{}) u))
             {}
             (core-numbers g)))
