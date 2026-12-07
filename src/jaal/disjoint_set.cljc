(ns jaal.disjoint-set
  "Persistent Disjoint Set Union (Union-Find) data structure.

   Maintains a partition of elements into disjoint sets with path compression
   and union by rank for O(α(n)) amortized `find` and `union`."
  (:refer-clojure :exclude [find]))

(defrecord DisjointSet [parents ranks])

(defn disjoint-set
  "Creates an empty disjoint set structure."
  []
  (->DisjointSet {} {}))

(defn add
  "Adds `x` as a singleton set if not already present.
   Returns `dsu` unchanged if `x` already exists."
  [dsu x]
  (if (contains? (:parents dsu) x)
    dsu
    (->DisjointSet (assoc (:parents dsu) x x)
                   (assoc (:ranks dsu) x 0))))

(defn find
  "Finds the representative root of the set containing `x`.
   Auto-adds `x` if absent and applies iterative path compression.
   Returns `[updated-dsu root]`."
  [dsu x]
  (let [parents (:parents dsu)]
    (if-not (contains? parents x)
      [(add dsu x) x]
      (loop [curr x
             path []]
        (let [parent (get parents curr)]
          (if (= parent curr)
            (if (clojure.core/empty? path)
              [dsu curr]
              (let [parents' (reduce #(assoc %1 %2 curr) parents path)]
                [(->DisjointSet parents' (:ranks dsu)) curr]))
            (recur parent (conj path curr))))))))

(defn- union-roots
  [dsu rx ry]
  (if (= rx ry)
    dsu
    (let [parents (:parents dsu)
          ranks   (:ranks dsu)
          rank-x  (get ranks rx 0)
          rank-y  (get ranks ry 0)]
      (cond
        (< rank-x rank-y)
        (->DisjointSet (assoc parents rx ry) ranks)

        (> rank-x rank-y)
        (->DisjointSet (assoc parents ry rx) ranks)

        :else
        (->DisjointSet (assoc parents ry rx)
                       (assoc ranks rx (inc rank-x)))))))

(defn union
  "Merges the sets containing `x` and `y` using union by rank.
   Auto-adds either element if not already present."
  [dsu x y]
  (let [[dsu1 rx] (find dsu x)
        [dsu2 ry] (find dsu1 y)]
    (union-roots dsu2 rx ry)))

(defn from-pairs
  "Builds a disjoint set by unioning each `[x y]` pair in `pairs`."
  [pairs]
  (reduce (fn [acc [x y]]
            (union acc x y))
          (disjoint-set)
          pairs))

(defn connected?
  "Checks whether `x` and `y` belong to the same set.
   Auto-adds missing elements and applies path compression.
   Returns `[updated-dsu boolean]`."
  [dsu x y]
  (let [[dsu1 rx] (find dsu x)
        [dsu2 ry] (find dsu1 y)]
    [dsu2 (= rx ry)]))

(defn size
  "Returns the total number of elements tracked by `dsu`."
  [dsu]
  (count (:parents dsu)))

(defn- find-root-readonly
  [parents x]
  (loop [curr x]
    (let [parent (get parents curr ::not-found)]
      (if (or (= parent ::not-found) (= parent curr))
        curr
        (recur parent)))))

(defn set-count
  "Returns the number of distinct disjoint sets in `dsu` (read-only)."
  [dsu]
  (let [parents (:parents dsu)]
    (count (reduce (fn [roots x]
                     (conj! roots (find-root-readonly parents x)))
                   (transient #{})
                   (keys parents)))))

(defn sets
  "Returns all disjoint sets as a vector of sets (read-only)."
  [dsu]
  (let [parents (:parents dsu)]
    (vec (vals (reduce (fn [groups x]
                         (let [r (find-root-readonly parents x)]
                           (update groups r (fnil conj #{}) x)))
                       {}
                       (keys parents))))))
