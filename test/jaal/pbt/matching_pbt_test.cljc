(ns jaal.pbt.matching-pbt-test
  "Property-based tests for jaal.matching: Hopcroft-Karp, Hungarian, Edmonds'
   Blossom (verified against exact brute-force oracle on small general graphs),
   and Gale-Shapley stability."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.matching :as matching]
            [jaal.pbt.generators :as g]))

;; =============================================================================
;; Helpers & Exact Oracles
;; =============================================================================

(defn- valid-matching?
  [g {:keys [matching pairs size]}]
  (and (= size (count pairs))
       (= (* 2 size) (count matching))
       (every? (fn [[u v]]
                 (and (not= u v)
                      (jaal/has-edge? g u v)
                      (= v (get matching u))
                      (= u (get matching v))))
               pairs)
       (= (* 2 size) (count (into #{} cat pairs)))))

(defn- maximal-matching?
  "True if no edge in `g` connects two distinct unmatched vertices."
  [g {:keys [matching]}]
  (every? (fn [[u nbrs]]
            (if (contains? matching u)
              true
              (every? (fn [v] (or (= u v) (contains? matching v))) (keys nbrs))))
          (:out-edges g)))

(defn- brute-force-max-matching-size
  "Exact branch-and-bound maximum matching size on small general undirected
   graphs (<= 10 vertices)."
  [g]
  (let [edges (vec (for [[u nbrs] (:out-edges g)
                         v        (keys nbrs)
                         :when    (neg? (compare u v))]
                     [u v]))
        m     (count edges)]
    (letfn [(dfs [idx used cur]
              (if (>= idx m)
                cur
                (let [[u v] (nth edges idx)
                      without (dfs (inc idx) used cur)]
                  (if (or (contains? used u) (contains? used v))
                    without
                    (max without (dfs (inc idx) (conj used u v) (inc cur)))))))]
      (dfs 0 #{} 0))))

(defn- brute-force-bipartite-optimal
  "Exact `[max-card min-weight max-weight]` over all maximum-cardinality
   matchings on a small bipartite graph."
  [g left]
  (let [n (count left)]
    (letfn [(dfs [idx used-r]
              ;; Returns [best-card best-min best-max]
              (if (>= idx n)
                [0 0 0]
                (let [u    (nth left idx)
                      ;; Option 0: leave u unmatched
                      base (dfs (inc idx) used-r)]
                  (reduce-kv
                   (fn [[bc bmin bmax :as best] v w]
                     (if (contains? used-r v)
                       best
                       (let [[sc smin smax] (dfs (inc idx) (conj used-r v))
                             c  (inc sc)
                             mn (+ w smin)
                             mx (+ w smax)]
                         (cond
                           (> c bc) [c mn mx]
                           (= c bc) [bc (min bmin mn) (max bmax mx)]
                           :else    best))))
                   base
                   (get-in g [:out-edges u] {})))))]
      (dfs 0 #{}))))

;; =============================================================================
;; Generators
;; =============================================================================

(defn- gen-bipartite-graph
  [max-side weight-gen]
  (gen/let [nl (gen/choose 0 max-side)
            nr (gen/choose 0 max-side)
            ne (gen/choose 0 (* nl nr))
            es (if (or (zero? nl) (zero? nr))
                 (gen/return [])
                 (gen/vector (gen/tuple (gen/choose 0 (dec nl))
                                        (gen/choose nl (+ nl nr -1))
                                        weight-gen)
                             ne))]
    (let [g0 (reduce (fn [gr i] (jaal/add-node gr i))
                     (jaal/undirected)
                     (range (+ nl nr)))]
      [(jaal/add-edges g0 es) (vec (range nl)) (vec (range nl (+ nl nr)))])))

(def ^:private gen-small-general-graph
  (gen/let [n  (gen/choose 0 9)
            e  (gen/choose 0 18)
            gr (g/gen-graph-custom :undirected n e (gen/return 1))]
    gr))

(def ^:private gen-larger-general-graph
  (gen/let [n  (gen/choose 0 16)
            e  (gen/choose 0 36)
            gr (g/gen-graph-custom :undirected n e (gen/return 1))]
    gr))

(def ^:private gen-stable-marriage-instance
  (gen/bind
   (gen/choose 0 7)
   (fn [n]
     (let [ls (vec (range n))
           rs (vec (range n (* 2 n)))]
       (if (zero? n)
         (gen/return [{} {}])
         (gen/let [l-lists (gen/vector (gen/shuffle rs) n)
                   r-lists (gen/vector (gen/shuffle ls) n)]
           [(zipmap ls l-lists) (zipmap rs r-lists)]))))))

;; =============================================================================
;; Properties
;; =============================================================================

(defspec hopcroft-karp-and-blossom-agree-on-bipartite-graphs 100
  (prop/for-all [[gr left right] (gen-bipartite-graph 7 (gen/return 1))]
    (let [hk (matching/hopcroft-karp gr)
          bl (matching/blossom gr)]
      (and (some? hk)
           (= (:size hk) (:size bl))
           (<= (:size hk) (min (count left) (count right)))
           (valid-matching? gr hk)
           (valid-matching? gr bl)
           (maximal-matching? gr hk)
           (maximal-matching? gr bl)))))

(defspec blossom-matches-exact-brute-force-on-small-general-graphs 100
  (prop/for-all [gr gen-small-general-graph]
    (let [res   (matching/blossom gr)
          exact (brute-force-max-matching-size gr)]
      (and (valid-matching? gr res)
           (= exact (:size res))))))

(defspec blossom-valid-and-maximal-on-larger-general-graphs 80
  (prop/for-all [gr gen-larger-general-graph]
    (let [res (matching/blossom gr)]
      (and (valid-matching? gr res)
           (maximal-matching? gr res)
           (<= (* 2 (:size res)) (jaal/order gr))))))

(defspec hungarian-matches-exact-brute-force-min-and-max-weight 80
  (prop/for-all [[gr left _right] (gen-bipartite-graph 4 (gen/choose -15 15))]
    (let [rmin (matching/hungarian gr {:mode :min})
          rmax (matching/hungarian gr {:mode :max})
          [exact-card exact-min exact-max] (brute-force-bipartite-optimal gr left)]
      (and (some? rmin)
           (some? rmax)
           (valid-matching? gr rmin)
           (valid-matching? gr rmax)
           (= exact-card (:size rmin) (:size rmax))
           (= exact-min (:total-weight rmin))
           (= exact-max (:total-weight rmax))
           (<= (:total-weight rmin) (:total-weight rmax))
           (= (:total-weight rmin)
              (reduce + 0 (map (fn [[u v]] (jaal/edge-data gr u v)) (:pairs rmin))))
           (= (:total-weight rmax)
              (reduce + 0 (map (fn [[u v]] (jaal/edge-data gr u v)) (:pairs rmax))))))))

(defspec gale-shapley-produces-stable-bijection 80
  (prop/for-all [[left-prefs right-prefs] gen-stable-marriage-instance]
    (let [{:keys [matches reverse]} (matching/gale-shapley left-prefs right-prefs)
          l-rank (reduce-kv (fn [m l ps] (assoc m l (zipmap ps (range)))) {} left-prefs)
          r-rank (reduce-kv (fn [m r ps] (assoc m r (zipmap ps (range)))) {} right-prefs)]
      (and (= (count left-prefs) (count matches) (count reverse))
           (every? (fn [[l r]] (= l (get reverse r))) matches)
           (every? (fn [[r l]] (= r (get matches l))) reverse)
           ;; Zero blocking pairs
           (not-any?
            (fn [[l ps]]
              (some (fn [r]
                      (let [cur-r (get matches l)
                            cur-l (get reverse r)]
                        (and (< (get-in l-rank [l r]) (get-in l-rank [l cur-r]))
                             (< (get-in r-rank [r l]) (get-in r-rank [r cur-l])))))
                    ps))
            left-prefs)))))
