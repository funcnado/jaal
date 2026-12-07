(ns jaal.pathfinding.path
  "Path representation helpers and reconstruction utilities.

   Paths in Jaal are plain maps `{:nodes [u1 u2 ... uk], :weight total}`."
  (:require [jaal.model :as model]))

(defn make-path
  "Constructs a path map `{:nodes nodes-vec, :weight weight}`."
  [nodes weight]
  {:nodes  (vec nodes)
   :weight weight})

(defn empty-path?
  "Returns true if `path` has no nodes."
  [path]
  (empty? (:nodes path)))

(defn path-length
  "Returns the number of edges in `path` (0 for empty or single-node paths)."
  [path]
  (max 0 (dec (count (:nodes path)))))

(defn start
  "Returns the starting node of `path`, or nil if empty."
  [path]
  (first (:nodes path)))

(defn finish
  "Returns the destination node of `path`, or nil if empty."
  [path]
  (peek (:nodes path)))

(defn edges
  "Returns a sequence of `[u v]` edge pairs traversed by `path`."
  [path]
  (partition 2 1 (:nodes path)))

(defn contains-node?
  "Returns true if `node-id` appears in `path`."
  [path node-id]
  (boolean (some #(= % node-id) (:nodes path))))

(defn reverse-path
  "Reverses the node sequence of `path`, preserving its weight."
  [path]
  (update path :nodes #(vec (rseq %))))

(defn reconstruct-nodes
  "Reconstructs a node vector `[from ... to]` from a `predecessors` map
   `{node parent}`."
  [predecessors from to]
  (loop [curr to
         acc  (list to)]
    (if (= curr from)
      (vec acc)
      (if (contains? predecessors curr)
        (let [p (get predecessors curr)]
          (recur p (conj acc p)))
        nil))))

(defn hydrate-path
  "Given a graph `g` and a sequence of `node-ids`, validates that every
   consecutive edge exists in `g` and computes the total weight.
   Returns `{:nodes [...], :weight total}`, or `nil` if invalid."
  ([g node-ids]
   (hydrate-path g node-ids {}))
  ([g node-ids opts]
   (let [zero    (get opts :zero 0)
         add     (get opts :add +)
         ns-vec  (vec node-ids)
         n       (count ns-vec)]
     (cond
       (zero? n)
       (make-path [] zero)

       (= 1 n)
       (when (model/has-node? g (nth ns-vec 0))
         (make-path ns-vec zero))

       :else
       (loop [i   0
              acc zero]
         (if (< i (dec n))
           (let [u (nth ns-vec i)
                 v (nth ns-vec (inc i))
                 w (model/edge-data g u v ::missing)]
             (if (= ::missing w)
               nil
               (recur (inc i) (add acc w))))
           (make-path ns-vec acc)))))))
