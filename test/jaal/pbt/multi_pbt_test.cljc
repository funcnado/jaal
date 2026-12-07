(ns jaal.pbt.multi-pbt-test
  "Property-based tests for jaal.multi: MultiGraph index & degree handshaking
   invariants, collapse laws (min/max/sum), edge-ID-aware traversal reachability,
   Eulerian edge-ID trail verification, and parallel-edge cycle / toposort laws."
  (:require #?(:clj  [clojure.test.check.clojure-test :refer [defspec]]
               :cljs [clojure.test.check.clojure-test :refer-macros [defspec]])
            [clojure.test.check.generators :as gen]
            #?(:clj  [clojure.test.check.properties :as prop]
               :cljs [clojure.test.check.properties :as prop :include-macros true])
            [jaal.core :as jaal]
            [jaal.multi :as multi]
            [jaal.pbt.generators :as g]
            [jaal.traversal :as t]))

(defn- gen-multigraph
  [max-n max-e]
  (gen/let [kind g/gen-graph-type
            n    (gen/choose 1 max-n)
            e    (gen/choose 0 max-e)
            es   (gen/vector (g/gen-edge-triple n (gen/choose 1 25)) e)]
    (let [mg0 (reduce multi/add-node (multi/new-graph kind) (range n))]
      (multi/add-edges mg0 es))))

(defn- valid-eulerian-edge-trail?
  "Verifies that `eids` uses every physical edge ID of `mg` exactly once and
   forms a continuous walk (and closes back to start when `closed?` is true)."
  [mg eids closed?]
  (let [all-ids (set (multi/edge-ids mg))]
    (and (= (count eids) (count all-ids))
         (= (set eids) all-ids)
         (if (multi/directed? mg)
           (let [edges (mapv #(multi/edge mg %) eids)]
             (and (every? (fn [[e1 e2]] (= (:to e1) (:from e2)))
                          (partition 2 1 edges))
                  (if closed?
                    (= (:to (peek edges)) (:from (first edges)))
                    true)))
           ;; Undirected: choose consistent orientation from first edge
           (let [edges (mapv #(multi/edge mg %) eids)
                 e0    (first edges)
                 try-start
                 (fn [start-node]
                   (let [end-node
                         (reduce (fn [curr {:keys [from to]}]
                                   (cond
                                     (= curr from) to
                                     (= curr to)   from
                                     :else         (reduced ::broken)))
                                 start-node
                                 edges)]
                     (and (not= ::broken end-node)
                          (if closed? (= end-node start-node) true))))]
             (boolean (or (try-start (:from e0)) (try-start (:to e0)))))))))

(defspec multigraph-handshaking-and-index-invariants 100
  (prop/for-all [mg (gen-multigraph 10 25)]
    (let [nodes (multi/nodes mg)
          ec    (multi/edge-count mg)]
      (and
       ;; Handshaking lemma
       (if (multi/undirected? mg)
         (= (* 2 ec) (reduce + 0 (map #(multi/degree mg %) nodes)))
         (and (= ec (reduce + 0 (map #(multi/out-degree mg %) nodes)))
              (= ec (reduce + 0 (map #(multi/in-degree mg %) nodes)))))
       ;; Every indexed edge ID exists in (:edges mg)
       (every? #(every? (partial multi/has-edge? mg) %) (vals (:out-edge-ids mg)))
       (every? #(every? (partial multi/has-edge? mg) %) (vals (:in-edge-ids mg)))))))

(defspec multigraph-collapse-min-max-sum-laws 80
  (prop/for-all [mg (gen-multigraph 8 24)]
    (let [g-first (multi/to-graph mg)
          g-min   (multi/to-graph-min mg)
          g-max   (multi/to-graph-max mg)
          g-sum   (multi/to-graph-sum mg)]
      (and (= (multi/order mg) (jaal/order g-first) (jaal/order g-min))
           (= (jaal/edge-count g-first) (jaal/edge-count g-min)
              (jaal/edge-count g-max) (jaal/edge-count g-sum))
           (every? (fn [[u nbrs]]
                     (every? (fn [[v w-first]]
                               (let [par (map :data (multi/edges-between mg u v))]
                                 (and (<= (jaal/edge-data g-min u v) w-first (jaal/edge-data g-max u v))
                                      (= (jaal/edge-data g-min u v) (reduce min par))
                                      (= (jaal/edge-data g-max u v) (reduce max par))
                                      (= (jaal/edge-data g-sum u v) (reduce + 0 par)))))
                             nbrs))
                   (:out-edges g-first))))))

(defspec multigraph-traversal-matches-simple-graph-reachability 80
  (prop/for-all [mg (gen-multigraph 10 25)]
    (let [simple (multi/to-graph mg)
          s-bfs  (set (t/bfs simple 0))
          m-bfs  (multi/bfs mg 0)
          m-dfs  (multi/dfs mg 0)]
      (and (= (count m-bfs) (count (set m-bfs)))
           (= (count m-dfs) (count (set m-dfs)))
           (= s-bfs (set m-bfs) (set m-dfs))))))

(defspec multigraph-eulerian-trails-exact-and-continuous 100
  (prop/for-all [mg (gen-multigraph 6 12)]
    (let [has-c? (multi/has-eulerian-circuit? mg)
          has-p? (multi/has-eulerian-path? mg)
          circ   (multi/eulerian-circuit mg)
          path   (multi/eulerian-path mg)]
      (and (if has-c? has-p? true)
           (if has-c?
             (and (some? circ) (valid-eulerian-edge-trail? mg circ true))
             (nil? circ))
           (if has-p?
             (and (some? path) (valid-eulerian-edge-trail? mg path false))
             (nil? path))))))

(defspec multigraph-cyclic-and-topological-sort-laws 80
  (prop/for-all [mg (gen-multigraph 8 18)]
    (and (= (multi/acyclic? mg) (not (multi/cyclic? mg)))
         (if (multi/directed? mg)
           (let [ts (multi/topological-sort mg)]
             (if (multi/cyclic? mg)
               (nil? ts)
               (let [pos (zipmap ts (range))]
                 (and (= (set (multi/nodes mg)) (set ts))
                      (every? (fn [{:keys [from to]}] (< (get pos from) (get pos to)))
                              (multi/all-edges mg))))))
           ;; Undirected: if any pair has >= 2 parallel edges, must be cyclic!
           (let [has-par? (some #(> (multi/edge-count mg (:from %) (:to %)) 1)
                                (multi/all-edges mg))]
             (if has-par? (multi/cyclic? mg) true))))))
