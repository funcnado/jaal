(ns jaal.bench
  "Criterium benchmark suite for core Jaal hot paths.

   Run all benchmarks:
     clojure -M:bench

   Filter by substring (case-insensitive):
     clojure -M:bench dijkstra louvain"
  (:require [clojure.math :as math]
            [clojure.string :as str]
            [criterium.core :as crit]
            [jaal.centrality :as cent]
            [jaal.community :as comm]
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.dag :as dag]
            [jaal.flow :as flow]
            [jaal.generator.classic :as classic]
            [jaal.generator.maze :as maze]
            [jaal.generator.random :as rng-gen]
            [jaal.mst :as mst]
            [jaal.pathfinding :as pf]
            [jaal.property :as prop]
            [jaal.traversal :as trav]))

(defn- format-time
  [secs]
  (cond
    (>= secs 1.0)  (format "%7.2f s " secs)
    (>= secs 1e-3) (format "%7.2f ms" (* secs 1e3))
    (>= secs 1e-6) (format "%7.2f us" (* secs 1e6))
    :else          (format "%7.2f ns" (* secs 1e9))))

(defn- build-layered-flow-net
  [layers width]
  (let [edges
        (concat
         (for [j (range width)] [:s [0 j] (+ 10 (mod (* 7 j) 20))])
         (for [l (range (dec layers))
               j (range width)
               dj [-1 0 1]
               :let [nj (+ j dj)]
               :when (<= 0 nj (dec width))]
           [[l j] [(inc l) nj] (+ 5 (mod (+ (* 3 l) (* 5 j) nj) 15))])
         (for [j (range width)] [[(dec layers) j] :t (+ 10 (mod (* 11 j) 20))]))]
    (jaal/from-edges :directed edges)))

(defn- make-benchmarks
  []
  (let [er-dir-2k    (rng-gen/erdos-renyi-gnm 2000 10000 {:kind :directed :seed 42})
        er-undir-1k  (rng-gen/erdos-renyi-gnm 1000 8000 {:kind :undirected :seed 42})
        er-dir-1k    (rng-gen/erdos-renyi-gnm 1000 8000 {:kind :directed :seed 42})
        edges-5k     (vec (for [i (range 20000)]
                            [(mod (* i 37) 5000) (mod (+ (* i 97) 13) 5000) (inc (mod i 100))]))
        flow-net     (build-layered-flow-net 10 20)
        sbm-300      (rng-gen/sbm 300 4 0.15 0.01 {:seed 42})
        grid-10x10   (classic/grid-2d 10 10)
        grid-6x6-dir (jaal/from-edges
                      :directed
                      (for [r (range 6)
                            c (range 6)
                            [dr dc] [[0 1] [1 0]]
                            :let [nr (+ r dr) nc (+ c dc)]
                            :when (and (< nr 6) (< nc 6))]
                        [[r c] [nr nc] 1]))
        dag-1k       (dag/from-edges!
                      (for [u (range 1000)
                            d [1 3 7 19]
                            :let [v (+ u d)]
                            :when (< v 1000)]
                        [u v (inc (mod (+ u v) 17))]))
        nonplanar    (jaal/add-edges grid-10x10 [[0 55 1] [5 90 1] [10 88 1] [20 77 1] [33 66 1]])]
    [["from-edges (5k V, 20k E)"       #(jaal/from-edges :directed edges-5k)]
     ["bfs (2k V, 10k E)"              #(trav/bfs er-dir-2k 0)]
     ["dfs (2k V, 10k E)"              #(trav/dfs er-dir-2k 0)]
     ["dijkstra (2k V, 10k E)"         #(pf/dijkstra er-dir-2k 0 1999)]
     ["all-shortest-paths (6x6 grid)"  #(pf/all-shortest-paths grid-6x6-dir [0 0] [5 5])]
     ["all-simple-paths (depth<=5)"    #(pf/all-simple-paths grid-6x6-dir [0 0] [2 3] {:max-depth 5})]
     ["tarjan-scc (2k V, 10k E)"       #(conn/tarjan er-dir-2k)]
     ["condensation (2k V, 10k E)"     #(conn/condensation er-dir-2k)]
     ["biconnected-comps (1k V, 8k E)" #(conn/biconnected-components er-undir-1k)]
     ["block-cut-tree (1k V, 8k E)"    #(conn/block-cut-tree er-undir-1k)]
     ["dag-longest-path (1k V, ~4k E)" #(dag/longest-path dag-1k)]
     ["kruskal-mst (1k V, 8k E)"       #(mst/kruskal er-undir-1k)]
     ["prim-mst (1k V, 8k E)"          #(mst/prim er-undir-1k)]
     ["dinic-max-flow (202 V, ~600 E)" #(flow/dinic flow-net :s :t)]
     ["pagerank (1k V, 8k E)"          #(cent/pagerank er-dir-1k {:max-iterations 20})]
     ["louvain (300 V, 4-block SBM)"   #(comm/louvain sbm-300 {:seed 42})]
     ["leiden (300 V, 4-block SBM)"    #(comm/leiden sbm-300 {:seed 42})]
     ["planar? true (10x10 grid)"      #(prop/planar? grid-10x10)]
     ["planar? false (100 V)"          #(prop/planar? nonplanar)]
     ["maze backtracker (30x30)"       #(maze/recursive-backtracker 30 30 {:seed 42})]]))

(defn -main
  "Runs the Criterium quick-benchmark suite and prints a summary table."
  [& args]
  (let [filters (map str/lower-case args)
        benches (cond->> (make-benchmarks)
                  (seq filters)
                  (filter (fn [[label _]]
                            (let [lc (str/lower-case label)]
                              (some #(str/includes? lc %) filters)))))]
    (println)
    (println (format "%-34s | %10s | %10s" "Benchmark" "Mean" "Std Dev"))
    (println (str/join (repeat 60 "-")))
    (doseq [[label f] benches]
      (let [res  (crit/quick-benchmark* f {:verbose false})
            mean (first (:mean res))
            sd   (math/sqrt (first (:variance res)))]
        (println (format "%-34s | %10s | %10s"
                         label
                         (format-time mean)
                         (format-time sd)))
        (flush)))
    (println)))
