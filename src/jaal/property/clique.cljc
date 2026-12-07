(ns jaal.property.clique
  "Clique-finding algorithms for undirected graphs using Bron-Kerbosch with
   Tomita pivoting: `all-maximal-cliques`, `max-clique`, and `k-cliques`."
  (:require [clojure.set :as cset]
            [jaal.model :as model]))

(defn- ensure-undirected!
  [g fn-name]
  (when-not (model/undirected? g)
    (throw (ex-info (str fn-name " expects an undirected graph")
                    {:kind (:kind g)}))))

(defn- simple-adj-sets
  "Builds `{u #{neighbors-excluding-u}}`."
  [g]
  (reduce-kv (fn [m u _]
               (assoc m u (disj (set (keys (get-in g [:out-edges u]))) u)))
             {}
             (:nodes g)))

(defn- choose-pivot
  [p x adj]
  (first
   (reduce (fn [[best-u best-d :as best] u]
             (let [d (count (cset/intersection (get adj u #{}) p))]
               (if (> d best-d) [u d] best)))
           [nil -1]
           (concat p x))))

(defn- bron-kerbosch
  [r p x adj acc]
  (cond
    (and (empty? p) (empty? x))
    (if (seq r) (conj acc r) acc)

    (empty? p)
    acc

    :else
    (let [pivot      (choose-pivot p x adj)
          candidates (cset/difference p (get adj pivot #{}))]
      (nth
       (reduce (fn [[p-cur x-cur res] v]
                 (let [nv   (get adj v #{})
                       res' (bron-kerbosch (conj r v)
                                           (cset/intersection p-cur nv)
                                           (cset/intersection x-cur nv)
                                           adj
                                           res)]
                   [(disj p-cur v) (conj x-cur v) res']))
               [p x acc]
               candidates)
       2))))

(defn all-maximal-cliques
  "Finds all maximal cliques in undirected graph `g` using Bron-Kerbosch with
   Tomita pivoting. Returns a vector of vertex sets `#{...}`.

   Throws if `g` is directed.
   Time complexity: O(3^(V/3)) worst case."
  [g]
  (ensure-undirected! g "all-maximal-cliques")
  (let [nodes (keys (:nodes g))]
    (if (empty? nodes)
      []
      (bron-kerbosch #{} (set nodes) #{} (simple-adj-sets g) []))))

(defn max-clique
  "Finds a maximum-cardinality clique in undirected graph `g`.
   Returns a vertex set `#{...}` (empty set for an empty graph).

   Throws if `g` is directed.
   Time complexity: O(3^(V/3)) worst case."
  [g]
  (ensure-undirected! g "max-clique")
  (let [cliques (all-maximal-cliques g)]
    (if (empty? cliques)
      #{}
      (reduce (fn [best c] (if (> (count c) (count best)) c best))
              #{}
              cliques))))

(defn- find-k-cliques
  [candidates k current adj acc]
  (cond
    (zero? k)
    (conj acc (set current))

    (< (count candidates) k)
    acc

    :else
    (loop [cs  candidates
           res acc]
      (if (< (count cs) k)
        res
        (let [u     (first cs)
              tail  (rest cs)
              u-nbr (get adj u #{})
              nexts (filterv #(contains? u-nbr %) tail)
              res'  (if (>= (count nexts) (dec k))
                      (find-k-cliques nexts (dec k) (conj current u) adj res)
                      res)]
          (recur tail res'))))))

(defn k-cliques
  "Finds all cliques of exact size `k` in undirected graph `g`.
   Returns a vector of vertex sets `#{...}` (`[]` when `k <= 0`).

   Throws if `g` is directed."
  [g k]
  (ensure-undirected! g "k-cliques")
  (cond
    (<= k 0) []
    (= k 1)  (mapv hash-set (keys (:nodes g)))
    :else    (let [nodes (vec (keys (:nodes g)))
                   adj   (simple-adj-sets g)]
               (find-k-cliques nodes k [] adj []))))
