(ns jaal.pbt.traversal-pbt-test
  "Property-based tests for jaal.traversal, jaal.traversal.implicit, and
   jaal.traversal.sort invariants, matching and extending Yog's traversal PBT suite."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.pbt.generators :as g]
            [jaal.traversal :as t]
            [jaal.traversal.implicit :as implicit]
            [jaal.traversal.sort :as sort]))

(def ^:private gen-nonempty-graph-and-node
  (gen/bind (gen/such-that #(pos? (jaal/order %)) g/gen-graph)
            (fn [graph]
              (gen/tuple (gen/return graph)
                         (gen/elements (vec (jaal/nodes graph)))))))

(def ^:private gen-nonempty-graph-and-pair
  (gen/bind (gen/such-that #(pos? (jaal/order %)) g/gen-graph)
            (fn [graph]
              (let [ns (vec (jaal/nodes graph))]
                (gen/tuple (gen/return graph)
                           (gen/elements ns)
                           (gen/elements ns))))))

;; =============================================================================
;; Walk & Reachability Properties
;; =============================================================================

(defspec bfs-visits-each-reachable-node-once 100
  (prop/for-all [[graph start] gen-nonempty-graph-and-node]
    (let [visited (t/bfs graph start)]
      (and (= start (first visited))
           (= (count visited) (count (set visited)))
           (every? #(jaal/has-node? graph %) visited)))))

(defspec all-traversal-orders-visit-same-reachable-set 100
  (prop/for-all [[graph start] gen-nonempty-graph-and-node]
    (let [bfs-set  (set (t/bfs graph start))
          dfs-set  (set (t/dfs graph start))
          best-set (set (t/best-first graph start (fn [_ w _] w)))
          rand-set (set (t/walk graph start :random))]
      (and (= bfs-set dfs-set)
           (= bfs-set best-set)
           (= bfs-set rand-set)))))

(defspec bfs-depths-are-non-decreasing-and-optimal 100
  (prop/for-all [[graph start] gen-nonempty-graph-and-node]
    (let [{:keys [order depths]}
          (t/fold-walk graph start {:order [] :depths {}}
                       (fn [{:keys [order depths]} node {:keys [depth]}]
                         [:continue {:order  (conj order depth)
                                     :depths (assoc depths node depth)}]))]
      (and (= order (vec (clojure.core/sort order)))
           (= 0 (get depths start))
           ;; Triangle inequality for unweighted edges: depth(v) <= depth(u) + 1
           (every? (fn [[u du]]
                     (every? (fn [v]
                               (<= (get depths v) (inc du)))
                             (jaal/successor-ids graph u)))
                   depths)))))

(defspec find-path-sound-complete-and-shortest 100
  (prop/for-all [[graph start target] gen-nonempty-graph-and-pair]
    (let [depths     (t/fold-walk graph start {}
                                  (fn [acc node {:keys [depth]}]
                                    [:continue (assoc acc node depth)]))
          reachable  (contains? depths target)
          path       (t/find-path graph start target)]
      (and (= reachable (t/reachable? graph start target))
           (if reachable
             (and (some? path)
                  (= start (first path))
                  (= target (peek path))
                  (= (count path) (count (set path)))
                  ;; Shortest unweighted path length == BFS depth + 1
                  (= (count path) (inc (get depths target)))
                  (every? (fn [[u v]] (jaal/has-edge? graph u v))
                          (partition 2 1 path)))
             (nil? path))))))

(defspec implicit-traversal-matches-explicit-graph 100
  (prop/for-all [[graph start] gen-nonempty-graph-and-node]
    (let [explicit-bfs (set (t/bfs graph start))
          implicit-bfs (set (implicit/walk start #(jaal/successor-ids graph %) {:order :bfs}))
          implicit-dfs (set (implicit/walk start #(jaal/successor-ids graph %) {:order :dfs}))]
      (and (= explicit-bfs implicit-bfs)
           (= explicit-bfs implicit-dfs)))))

(defspec random-walk-produces-valid-trail 100
  (prop/for-all [[graph start] gen-nonempty-graph-and-node
                 steps         (gen/choose 0 25)]
    (let [trail (t/random-walk graph start steps)]
      (and (= start (first trail))
           (<= 1 (count trail) (inc steps))
           (every? (fn [[u v]] (jaal/has-edge? graph u v))
                   (partition 2 1 trail))
           (or (= (count trail) (inc steps))
               (zero? (jaal/out-degree graph (peek trail))))))))

;; =============================================================================
;; Topological Sort Properties
;; =============================================================================

(defn- valid-topological-order?
  [graph ordered]
  (let [pos (zipmap ordered (range))]
    (and (= (count ordered) (jaal/order graph))
         (= (set ordered) (set (jaal/nodes graph)))
         (every? (fn [u]
                   (every? (fn [v] (< (get pos u) (get pos v)))
                           (jaal/successor-ids graph u)))
                 ordered))))

(defspec dag-topological-sorts-always-succeed-and-respect-edges 100
  (prop/for-all [graph g/gen-dag]
    (let [kahn (sort/topological-sort graph)
          lex  (sort/lexicographical-topological-sort graph)]
      (and (some? kahn)
           (some? lex)
           (valid-topological-order? graph kahn)
           (valid-topological-order? graph lex)))))

(defspec directed-graph-kahn-and-lex-agree-on-acyclicity 100
  (prop/for-all [graph g/gen-directed-graph]
    (let [kahn (sort/topological-sort graph)
          lex  (sort/lexicographical-topological-sort graph)]
      (if (nil? kahn)
        (nil? lex)
        (and (some? lex)
             (valid-topological-order? graph kahn)
             (valid-topological-order? graph lex))))))

(defspec lexicographical-topological-sort-picks-minimum-available 100
  (prop/for-all [graph g/gen-dag]
    (let [ordered (sort/lexicographical-topological-sort graph)]
      ;; At each step, the emitted node must be the smallest (by [data id])
      ;; among all not-yet-emitted nodes whose predecessors are all emitted.
      (loop [remaining ordered
             emitted   #{}]
        (if-let [u (first remaining)]
          (let [available (filter (fn [n]
                                    (and (not (contains? emitted n))
                                         (every? #(contains? emitted %)
                                                 (jaal/predecessor-ids graph n))))
                                  (jaal/nodes graph))
                best      (first (sort-by (fn [n] [(jaal/node-data graph n) n]) available))]
            (if (= u best)
              (recur (rest remaining) (conj emitted u))
              false))
          true)))))
