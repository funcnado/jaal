(ns ^:no-doc jaal.internal.queue
  "Portable persistent FIFO queue helpers for Clojure and ClojureScript.

   Wraps the built-in `PersistentQueue` with O(1) enqueue, peek, and dequeue."
  (:refer-clojure :exclude [empty? peek pop]))

(def empty-queue
  "An empty persistent FIFO queue."
  #?(:clj  clojure.lang.PersistentQueue/EMPTY
     :cljs #queue []))

(defn queue
  "Creates a persistent FIFO queue, optionally populated from `coll`."
  ([]
   empty-queue)
  ([coll]
   (into empty-queue coll)))

(defn empty?
  "Returns true if `q` contains no elements."
  [q]
  (clojure.core/empty? q))

(defn size
  "Returns the number of elements in `q`."
  [q]
  (count q))

(defn peek
  "Returns the front element of `q`, or nil if empty."
  [q]
  (clojure.core/peek q))

(defn pop
  "Returns a new queue with the front element removed."
  [q]
  (clojure.core/pop q))

(defn enqueue
  "Adds `x` to the back of `q` in O(1) time."
  [q x]
  (conj q x))

(defn enqueue-all
  "Adds all elements of `coll` to the back of `q` in order."
  [q coll]
  (into q coll))

(defn dequeue
  "Removes and returns `[front rest-queue]` from `q`, or nil if `q` is empty.
   Safely distinguishes empty queues from queues containing nil elements."
  [q]
  (when-not (clojure.core/empty? q)
    [(clojure.core/peek q) (clojure.core/pop q)]))

(defn to-vec
  "Returns a vector of elements in `q` in FIFO order."
  [q]
  (vec q))
