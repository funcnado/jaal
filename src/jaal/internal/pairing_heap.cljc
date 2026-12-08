(ns ^:no-doc jaal.internal.pairing-heap
  "Persistent Pairing Heap priority queue.

   Provides O(1) `push`, `peek`, and `merge`, and O(log n) amortized `pop`.
   Uses an iterative two-pass pairing combine so popping never overflows the
   stack even on degenerately wide heaps."
  (:refer-clojure :exclude [empty? merge peek pop]))

(defrecord HeapNode [value children])

(defrecord PairingHeap [root size cmp])

(defn- default-cmp
  "Default min-heap comparator supporting any `Comparable` Clojure value
   (numbers, strings, keywords, vectors)."
  [a b]
  (<= (compare a b) 0))

(defn- merge-nodes
  [n1 n2 cmp]
  (cond
    (nil? n1) n2
    (nil? n2) n1
    (cmp (:value n1) (:value n2))
    (->HeapNode (:value n1) (conj (:children n1) n2))
    :else
    (->HeapNode (:value n2) (conj (:children n2) n1))))

(defn- combine
  "Iterative two-pass pairing merge of child subheaps (O(1) stack space)."
  [children cmp]
  (cond
    (nil? (seq children)) nil
    (nil? (next children)) (first children)
    :else
    ;; Pass 1 (left-to-right): pair adjacent children, accumulating in reverse.
    (let [paired (loop [cs  children
                        acc ()]
                   (if-let [c1 (first cs)]
                     (if-let [c2 (second cs)]
                       (recur (nnext cs) (conj acc (merge-nodes c1 c2 cmp)))
                       (conj acc c1))
                     acc))]
      ;; Pass 2 (right-to-left): fold reversed pairs back into a single heap.
      (loop [ps  (rest paired)
             res (first paired)]
        (if-let [p (first ps)]
          (recur (rest ps) (merge-nodes p res cmp))
          res)))))

(defn heap
  "Creates an empty pairing heap.

   With no arguments, creates a min-heap ordered by `compare`.
   With `cmp`, uses `(cmp a b)` which must return truthy when `a` has higher
   or equal priority than `b` (e.g. `>=` for a max-heap)."
  ([]
   (->PairingHeap nil 0 default-cmp))
  ([cmp]
   (->PairingHeap nil 0 cmp)))

(defn empty?
  "Returns true if `h` contains no elements."
  [h]
  (nil? (:root h)))

(defn size
  "Returns the number of elements in `h` in O(1) time."
  [h]
  (:size h))

(defn peek
  "Returns the highest-priority element without removing it, or nil if empty."
  [h]
  (when-let [r (:root h)]
    (:value r)))

(defn push
  "Inserts `val` into `h` in O(1) time."
  [h val]
  (let [cmp (:cmp h)]
    (->PairingHeap (merge-nodes (:root h) (->HeapNode val ()) cmp)
                   (inc (:size h))
                   cmp)))

(defn pop
  "Removes and returns `[min-val new-heap]`, or nil if `h` is empty.
   Runs in O(log n) amortized time."
  [h]
  (when-let [root (:root h)]
    (let [cmp (:cmp h)]
      [(:value root)
       (->PairingHeap (combine (:children root) cmp)
                      (dec (:size h))
                      cmp)])))

(defn merge
  "Merges two pairing heaps in O(1) time.
   When both heaps are non-empty, uses the comparator of `h1`."
  [h1 h2]
  (cond
    (empty? h2) h1
    (empty? h1) h2
    :else
    (let [cmp (:cmp h1)]
      (->PairingHeap (merge-nodes (:root h1) (:root h2) cmp)
                     (+ (:size h1) (:size h2))
                     cmp))))

(defn from-seq
  "Builds a pairing heap from `coll`, optionally using custom comparator `cmp`."
  ([coll]
   (from-seq coll default-cmp))
  ([coll cmp]
   (reduce push (heap cmp) coll)))

(defn to-vec
  "Drains `h` into a vector ordered by priority."
  [h]
  (loop [cur h
         acc (transient [])]
    (if-let [[v nxt] (pop cur)]
      (recur nxt (conj! acc v))
      (persistent! acc))))
