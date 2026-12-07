(ns jaal.community.local
  "Local community detection via seed-set fitness maximization
   (Lancichinetti et al. 2009):
   `f(S) = k_in(S) / (k_in(S) + k_out(S))^alpha`."
  (:require [clojure.math :as math]
            [jaal.model :as model]))

(defn- symmetric-weighted-nbrs
  [g u weight-fn]
  (let [out-m (reduce-kv (fn [acc v w]
                           (if (= u v) acc (assoc acc v (weight-fn w))))
                         {}
                         (get-in g [:out-edges u]))]
    (if (model/undirected? g)
      out-m
      (reduce-kv (fn [acc v w]
                   (if (= u v) acc (update acc v (fnil + 0.0) (weight-fn w))))
                 out-m
                 (get-in g [:in-edges u])))))

(defn- fitness
  [k-in k-out alpha]
  (let [tot (+ k-in k-out)]
    (if (<= tot 0.0)
      0.0
      (/ k-in (math/pow tot alpha)))))

(defn- compute-k-in-out
  [g s-set weight-fn]
  (reduce (fn [[ki ko] u]
            (reduce-kv (fn [[i o] v w]
                         (if (contains? s-set v)
                           [(+ i w) o]
                           [i (+ o w)]))
                       [ki ko]
                       (symmetric-weighted-nbrs g u weight-fn)))
          [0.0 0.0]
          s-set))

(defn detect
  "Detects the local community surrounding `seeds` (a collection of seed node
   IDs) by greedily adding frontier vertices (and pruning non-seed members) that
   maximize local fitness `f(S) = k_in / (k_in + k_out)^alpha`.

   `opts` (optional map):
   - `:alpha`          — resolution exponent > 0 (default `1.0`; larger = tighter)
   - `:max-iterations` — iteration cap (default `1000`)
   - `:weight-fn`      — numeric edge weight extractor

   Returns a set `#{node ...}` of node IDs in the detected local community."
  ([g seeds] (detect g seeds {}))
  ([g seeds opts]
   (let [alpha     (double (get opts :alpha 1.0))
         max-iters (get opts :max-iterations 1000)
         weight-fn (get opts :weight-fn (fn [w] (if (number? w) (double w) 1.0)))]
     (when-not (pos? alpha)
       (throw (ex-info (str "Expected positive :alpha, got: " (pr-str alpha)) {:alpha alpha})))
     (when-not (and (integer? max-iters) (>= max-iters 0))
       (throw (ex-info (str "Expected non-negative integer :max-iterations, got: " (pr-str max-iters))
                       {:max-iterations max-iters})))
     (let [seed-set (into #{} (filter #(model/has-node? g %) seeds))]
       (if (empty? seed-set)
         #{}
         (let [[ki0 ko0] (compute-k-in-out g seed-set weight-fn)]
           (loop [iter  0
                  s-set seed-set
                  k-in  ki0
                  k-out ko0]
             (if (>= iter max-iters)
               s-set
               (let [cur-fit  (fitness k-in k-out alpha)
                     ;; Build frontier: all neighbors outside s-set
                     frontier (reduce (fn [fr u]
                                        (reduce-kv (fn [f v _]
                                                     (if (contains? s-set v) f (conj f v)))
                                                   fr
                                                   (symmetric-weighted-nbrs g u weight-fn)))
                                      #{}
                                      s-set)
                     ;; Find best frontier vertex to add
                     best-add (reduce
                               (fn [best v]
                                 (let [vnbrs (symmetric-weighted-nbrs g v weight-fn)
                                       [w-in w-out] (reduce-kv (fn [[wi wo] nb w]
                                                                 (if (contains? s-set nb)
                                                                   [(+ wi w) wo]
                                                                   [wi (+ wo w)]))
                                                               [0.0 0.0]
                                                               vnbrs)
                                       ;; Adding v adds 2*w_in to k_in, and (w_out - w_in) to k_out
                                       ki'   (+ k-in (* 2.0 w-in))
                                       ko'   (+ k-out (- w-out w-in))
                                       fit'  (fitness ki' ko' alpha)]
                                   (if (and (> fit' (+ cur-fit 1e-12))
                                            (or (nil? best) (> fit' (:fit best))))
                                     {:node v :fit fit' :k-in ki' :k-out ko'}
                                     best)))
                               nil
                               frontier)]
                 (if-not best-add
                   s-set
                   ;; Add best-add, then optionally prune any non-seed node whose removal increases fitness
                   (let [s1  (conj s-set (:node best-add))
                         ki1 (:k-in best-add)
                         ko1 (:k-out best-add)
                         [s2 ki2 ko2]
                         (loop [cur-s s1
                                cki   ki1
                                cko   ko1]
                           (let [cfit     (fitness cki cko alpha)
                                 best-rem (reduce
                                           (fn [best u]
                                             (if (contains? seed-set u)
                                               best
                                               (let [unbrs (symmetric-weighted-nbrs g u weight-fn)
                                                     [w-in w-out] (reduce-kv (fn [[wi wo] nb w]
                                                                               (if (contains? cur-s nb)
                                                                                 [(+ wi w) wo]
                                                                                 [wi (+ wo w)]))
                                                                             [0.0 0.0]
                                                                             unbrs)
                                                     ki'   (- cki (* 2.0 w-in))
                                                     ko'   (+ cko (- w-in w-out))
                                                     fit'  (fitness ki' ko' alpha)]
                                                 (if (and (> fit' (+ cfit 1e-12))
                                                          (or (nil? best) (> fit' (:fit best))))
                                                   {:node u :fit fit' :k-in ki' :k-out ko'}
                                                   best))))
                                           nil
                                           cur-s)]
                             (if best-rem
                               (recur (disj cur-s (:node best-rem)) (:k-in best-rem) (:k-out best-rem))
                               [cur-s cki cko])))]
                     (recur (inc iter) s2 ki2 ko2))))))))))))
