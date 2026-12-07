(ns jaal.traversal.implicit
  "Implicit graph traversal — BFS, DFS, Best-First, and Random exploration on
   graphs defined by a `(successors-fn state)` function rather than a
   materialized `Graph`.

   Supports stateful folding with 3-way control signals (`:continue`, `:stop`,
   `:halt`), traversal metadata (`{:depth :parent}`), and optional `:key-fn`
   deduplication for state-space search."
  (:require [jaal.internal.pairing-heap :as pq]
            [jaal.internal.queue :as q]
            [jaal.internal.rng :as rng]))

(defn- normalize-order
  [order]
  (case order
    (:breadth-first :bfs) :breadth-first
    (:depth-first :dfs)   :depth-first
    :best-first           :best-first
    :random               :random
    (throw (ex-info (str "Invalid traversal order: " (pr-str order)
                         ". Expected :breadth-first (:bfs), :depth-first (:dfs), :best-first, or :random.")
                    {:order order}))))

(defn- validate-control
  [res]
  (when-not (and (vector? res) (= 2 (count res)))
    (throw (ex-info (str "Folder must return [control acc], got: " (pr-str res))
                    {:result res})))
  (let [ctrl (first res)]
    (when-not (contains? #{:continue :stop :halt} ctrl)
      (throw (ex-info (str "Invalid walk control signal: " (pr-str ctrl)
                           ". Expected :continue, :stop, or :halt.")
                      {:control ctrl}))))
  res)

(defn- fold-bfs
  [from successors-fn initial folder key-fn]
  (let [start-meta {:depth 0 :parent nil}]
    (loop [frontier (q/enqueue q/empty-queue [from start-meta])
           visited  #{}
           acc      initial]
      (if-let [[[node meta] rest-q] (q/dequeue frontier)]
        (let [k (key-fn node)]
          (if (contains? visited k)
            (recur rest-q visited acc)
            (let [[ctrl acc'] (validate-control (folder acc node meta))
                  visited'    (conj visited k)]
              (case ctrl
                :halt acc'
                :stop (recur rest-q visited' acc')
                :continue
                (let [next-depth (inc (:depth meta))
                      next-q     (reduce (fn [q-acc nxt]
                                           (if (contains? visited' (key-fn nxt))
                                             q-acc
                                             (q/enqueue q-acc [nxt {:depth  next-depth
                                                                    :parent node}])))
                                         rest-q
                                         (successors-fn node))]
                  (recur next-q visited' acc'))))))
        acc))))

(defn- fold-dfs
  [from successors-fn initial folder key-fn]
  (let [start-meta {:depth 0 :parent nil}]
    (loop [stack   (list [from start-meta])
           visited #{}
           acc     initial]
      (if-let [[node meta] (first stack)]
        (let [rest-stack (rest stack)
              k          (key-fn node)]
          (if (contains? visited k)
            (recur rest-stack visited acc)
            (let [[ctrl acc'] (validate-control (folder acc node meta))
                  visited'    (conj visited k)]
              (case ctrl
                :halt acc'
                :stop (recur rest-stack visited' acc')
                :continue
                (let [next-depth (inc (:depth meta))
                      next-stack (reduce (fn [stk nxt]
                                           (if (contains? visited' (key-fn nxt))
                                             stk
                                             (conj stk [nxt {:depth  next-depth
                                                             :parent node}])))
                                         rest-stack
                                         (reverse (successors-fn node)))]
                  (recur next-stack visited' acc'))))))
        acc))))

(defn- fold-best-first
  [from successors-fn initial folder key-fn priority-fn]
  (let [start-meta {:depth 0 :parent nil}
        cmp        #(<= (compare (first %1) (first %2)) 0)
        init-pq    (pq/push (pq/heap cmp) [0 [from start-meta]])]
    (loop [frontier init-pq
           visited  #{}
           acc      initial]
      (if-let [[[_ [node meta]] rest-pq] (pq/pop frontier)]
        (let [k (key-fn node)]
          (if (contains? visited k)
            (recur rest-pq visited acc)
            (let [[ctrl acc'] (validate-control (folder acc node meta))
                  visited'    (conj visited k)]
              (case ctrl
                :halt acc'
                :stop (recur rest-pq visited' acc')
                :continue
                (let [next-depth (inc (:depth meta))
                      next-pq    (reduce (fn [pq-acc nxt]
                                           (if (contains? visited' (key-fn nxt))
                                             pq-acc
                                             (let [nxt-meta {:depth  next-depth
                                                             :parent node}
                                                   prio     (priority-fn nxt nxt-meta)]
                                               (pq/push pq-acc [prio [nxt nxt-meta]]))))
                                         rest-pq
                                         (successors-fn node))]
                  (recur next-pq visited' acc'))))))
        acc))))

(defn fold-walk
  "Folds over an implicit graph starting from `from` without materializing it.

   - `from`: initial node/state
   - `successors-fn`: `(fn [state])` returning a sequence of successor states
   - `initial`: initial accumulator value
   - `folder`: `(fn [acc state meta])` returning `[control new-acc]` where
     `control` is one of:
       - `:continue` — expand `state`'s successors normally
       - `:stop`     — prune `state`'s successors, continue exploring frontier
       - `:halt`     — abort traversal immediately and return `new-acc`
     and `meta` is `{:depth n, :parent prev-state}`.
   - `opts` (optional map):
       - `:order`       — `:breadth-first` / `:bfs` (default), `:depth-first` / `:dfs`,
                          `:best-first`, or `:random`
       - `:key-fn`      — `(fn [state])` deduplication key (default `identity`)
       - `:priority-fn` — required for `:best-first`; `(fn [state meta])` returning
                          a comparable priority (lower values visited first)"
  ([from successors-fn initial folder]
   (fold-walk from successors-fn initial folder {}))
  ([from successors-fn initial folder opts]
   (let [order  (normalize-order (get opts :order :breadth-first))
         key-fn (get opts :key-fn identity)]
     (case order
       :breadth-first
       (fold-bfs from successors-fn initial folder key-fn)

       :depth-first
       (fold-dfs from successors-fn initial folder key-fn)

       :best-first
       (let [priority-fn (:priority-fn opts)]
         (when-not (ifn? priority-fn)
           (throw (ex-info ":priority-fn is required for :best-first traversal"
                           {:opts opts})))
         (fold-best-first from successors-fn initial folder key-fn priority-fn))

       :random
       (let [prio-fn (if (some? (:seed opts))
                       (let [st (atom (rng/create (:seed opts)))]
                         (fn [_ _]
                           (let [[x s'] (rng/next-double @st)]
                             (reset! st s')
                             x)))
                       (fn [_ _] (rand)))]
         (fold-best-first from successors-fn initial folder key-fn prio-fn))))))

(defn walk
  "Walks an implicit graph from `from`, returning visited states as a vector.
   Accepts the same `opts` map as `fold-walk`."
  ([from successors-fn]
   (walk from successors-fn {}))
  ([from successors-fn opts]
   (persistent!
    (fold-walk from
               successors-fn
               (transient [])
               (fn [acc node _meta] [:continue (conj! acc node)])
               opts))))

(defn walk-until
  "Walks an implicit graph from `from`, halting (inclusive) when `(pred state)`
   is truthy. Returns visited states as a vector."
  ([from successors-fn pred]
   (walk-until from successors-fn pred {}))
  ([from successors-fn pred opts]
   (persistent!
    (fold-walk from
               successors-fn
               (transient [])
               (fn [acc node _meta]
                 (let [acc' (conj! acc node)]
                   (if (pred node)
                     [:halt acc']
                     [:continue acc'])))
               opts))))

(defn- reconstruct-path
  [parents key-fn target]
  (loop [curr target
         acc  (list target)]
    (let [k (key-fn curr)]
      (if (contains? parents k)
        (let [p (get parents k)]
          (recur p (conj acc p)))
        (vec acc)))))

(defn find-path
  "Finds a shortest path (by edge count) in an implicit graph from `from` to
   the first state satisfying `(goal-pred state)` using BFS.
   Returns a vector of states `[from ... goal]`, or nil if unreachable.

   Supports `:key-fn` in `opts` for custom state deduplication."
  ([from successors-fn goal-pred]
   (find-path from successors-fn goal-pred {}))
  ([from successors-fn goal-pred opts]
   (let [key-fn (get opts :key-fn identity)
         result (fold-walk
                 from
                 successors-fn
                 {:parents {} :found? false :found nil}
                 (fn [{:keys [parents] :as acc} node meta]
                   (let [k        (key-fn node)
                         parents' (if (and (pos? (:depth meta))
                                           (not (contains? parents k)))
                                    (assoc parents k (:parent meta))
                                    parents)]
                     (if (goal-pred node)
                       [:halt {:parents parents' :found? true :found node}]
                       [:continue (assoc acc :parents parents')])))
                 (assoc opts :order :breadth-first))]
     (when (:found? result)
       (reconstruct-path (:parents result) key-fn (:found result))))))
