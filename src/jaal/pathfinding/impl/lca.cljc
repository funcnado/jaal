(ns ^:no-doc jaal.pathfinding.impl.lca
  "Lowest Common Ancestor (LCA) and tree distance queries via binary lifting.

   Preprocessing: O(V log V) time & space.
   LCA / tree-distance queries: O(log V) time."
  (:require [clojure.math :as math]
            [jaal.internal.queue :as q]
            [jaal.model :as model]))

(defrecord LCAState [root max-log depth up])

(defn- bfs-tree
  [g root]
  (let [out (:out-edges g)]
    (loop [frontier (q/enqueue q/empty-queue [root 0 ::no-parent])
           depth    {}
           parent   {}
           visited  #{root}]
      (if-let [[[u d par] rest-q] (q/dequeue frontier)]
        (let [depth'  (assoc depth u d)
              parent' (assoc parent u (when (not= ::no-parent par) par))
              nbrs    (keys (get out u))
              cycle?  (boolean (some #(and (not= % par) (contains? visited %)) nbrs))]
          (when-not cycle?
            (let [[q' vis'] (reduce (fn [[q-acc vis-acc] v]
                                      (if (contains? vis-acc v)
                                        [q-acc vis-acc]
                                        [(q/enqueue q-acc [v (inc d) u])
                                         (conj vis-acc v)]))
                                    [rest-q visited]
                                    nbrs)]
              (recur q' depth' parent' vis'))))
        (when (= (count depth) (model/order g))
          {:depth depth :parent parent})))))

(defn- build-lifting-table
  [parent-0 nodes max-log]
  (let [up-0 (reduce (fn [m v] (assoc m v (get parent-0 v))) {} nodes)]
    (loop [k   1
           acc [up-0]]
      (if (< k max-log)
        (let [prev (nth acc (dec k))
              nxt  (reduce (fn [m v]
                             (let [p (get prev v)]
                               (assoc m v (when (some? p) (get prev p)))))
                           {}
                           nodes)]
          (recur (inc k) (conj acc nxt)))
        acc))))

(defn preprocess
  "Preprocesses a tree `g` rooted at `root` for O(log V) LCA and distance
   queries using binary lifting.

   Returns an `LCAState` record, or `nil` if `root` is absent or `g` is not a
   valid tree connected from `root`."
  [g root]
  (when (model/has-node? g root)
    (when-let [{:keys [depth parent]} (bfs-tree g root)]
      (let [nodes   (vec (keys (:nodes g)))
            n       (count nodes)
            max-log (if (<= n 1)
                      1
                      (inc (long (math/floor (/ (math/log n) (math/log 2.0))))))
            up      (build-lifting-table parent nodes max-log)]
        (->LCAState root max-log depth up)))))

(defn lca
  "Returns the lowest common ancestor of `a` and `b` in preprocessed `state`,
   or `nil` if either node is not in the tree."
  [state a b]
  (let [{:keys [max-log depth up]} state]
    (when (and (contains? depth a) (contains? depth b))
      (let [[u v]    (if (< (get depth a) (get depth b)) [b a] [a b])
            diff     (- (get depth u) (get depth v))
            ;; Lift deeper node u up to the same depth as v
            u-lifted (loop [k (dec max-log)
                            x u]
                       (if (>= k 0)
                         (if (not= 0 (bit-and diff (bit-shift-left 1 k)))
                           (recur (dec k) (get (nth up k) x))
                           (recur (dec k) x))
                         x))]
        (if (= u-lifted v)
          u-lifted
          (let [[u-final _]
                (loop [k  (dec max-log)
                       cu u-lifted
                       cv v]
                  (if (>= k 0)
                    (let [pu (get (nth up k) cu)
                          pv (get (nth up k) cv)]
                      (if (and (some? pu) (some? pv) (not= pu pv))
                        (recur (dec k) pu pv)
                        (recur (dec k) cu cv)))
                    [cu cv]))]
            (get (nth up 0) u-final)))))))

(defn tree-distance
  "Returns the unweighted edge distance between `a` and `b` in preprocessed
   tree `state`, or `nil` if either node is not in the tree."
  [state a b]
  (when-let [anc (lca state a b)]
    (let [depth (:depth state)]
      (- (+ (get depth a) (get depth b))
         (* 2 (get depth anc))))))
