(ns ^:no-doc jaal.community.impl.clique-percolation
  "Clique Percolation Method (CPM) for overlapping community detection
   (Palla et al. 2005).

   Finds maximal chains of k-cliques where adjacent k-cliques share k - 1
   vertices, allowing nodes to belong to multiple overlapping communities."
  (:require [jaal.community.metrics :as metrics]
            [jaal.disjoint-set :as ds]
            [jaal.model :as model]
            [jaal.property.clique :as clique]))

(defn- combinations
  [coll k]
  (let [v (vec coll)
        n (count v)]
    (cond
      (zero? k) [[]]
      (> k n)   []
      (= k n)   [v]
      :else
      (letfn [(step [idx rem acc]
                (if (zero? rem)
                  [acc]
                  (mapcat (fn [i]
                            (step (inc i) (dec rem) (conj acc (nth v i))))
                          (range idx (- n rem -1)))))]
        (step 0 k [])))))

(defn detect-overlapping
  "Detects overlapping k-clique percolation communities in undirected graph `g`.

   `opts` (optional map):
   - `:k` — clique size >= 2 (default `3`, triangle percolation)

   Returns `{:memberships {node #{cid ...}}, :communities {cid #{node ...}},
            :num-communities count}`.
   Throws if `g` is directed or `k < 2`."
  ([g] (detect-overlapping g {}))
  ([g opts]
   (when-not (model/undirected? g)
     (throw (ex-info "clique-percolation expects an undirected graph" {:kind (:kind g)})))
   (let [k (get opts :k 3)]
     (when-not (and (integer? k) (>= k 2))
       (throw (ex-info (str "Expected integer :k >= 2, got: " (pr-str k)) {:k k})))
     (let [k-clqs (vec (distinct
                        (mapcat (fn [mc]
                                  (if (>= (count mc) k)
                                    (map set (combinations mc k))
                                    []))
                                (clique/all-maximal-cliques g))))
           m      (count k-clqs)]
       (if (zero? m)
         {:memberships {} :communities {} :num-communities 0}
         ;; Inverted index: every (k-1)-subset -> list of k-clique indices containing it
         (let [sub-idx (reduce-kv (fn [idx-m ci clq]
                                    (reduce (fn [im u]
                                              (update im (disj clq u) (fnil conj []) ci))
                                            idx-m
                                            clq))
                                  {}
                                  k-clqs)
               dsu0    (reduce ds/add (ds/disjoint-set) (range m))
               dsu1    (reduce (fn [dsu clique-idxs]
                                 (let [first-c (first clique-idxs)]
                                   (reduce (fn [d ci] (ds/union d first-c ci))
                                           dsu
                                           (rest clique-idxs))))
                               dsu0
                               (vals sub-idx))
               comps   (ds/sets dsu1)
               comms   (into {}
                             (map-indexed
                              (fn [cid c-idxs]
                                [cid (reduce (fn [s ci] (into s (nth k-clqs ci))) #{} c-idxs)])
                              comps))
               members (reduce-kv (fn [m cid node-set]
                                    (reduce (fn [a u] (update a u (fnil conj #{}) cid))
                                            m
                                            node-set))
                                  {}
                                  comms)]
           {:memberships     members
            :communities     comms
            :num-communities (count comms)}))))))

(defn to-partition
  "Converts an overlapping CPM result into a disjoint partition map by assigning
   each covered node to its lowest community ID."
  [{:keys [memberships]}]
  (let [asgn (reduce-kv (fn [m u cids]
                          (assoc m u (reduce min cids)))
                        {}
                        memberships)]
    (metrics/normalize-partition asgn)))
