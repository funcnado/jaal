# Cookbook & End-to-End Recipes

Practical, multi-namespace recipes showing how Jaal's models, algorithms, and pure renderers compose together.

## 1. Build-System Task Scheduler (`jaal.dag` + `jaal.transform`)

Model task dependencies with enforced acyclicity, compute parallel execution waves, identify the critical path, and strip redundant transitive dependencies:

```clojure
(require '[jaal.core :as jaal]
         '[jaal.dag :as dag]
         '[jaal.transform :as tx])

(def build-dag
  (-> (dag/new-dag)
      (dag/add-edges! [[:checkout :deps 4]
                       [:deps :compile 12]
                       [:deps :lint 3]
                       [:compile :unit-test 8]
                       [:compile :bundle 5]
                       [:lint :package 2]
                       [:unit-test :package 2]
                       [:bundle :package 2]
                       ;; Redundant direct edge already implied via :deps -> :lint -> :package
                       [:checkout :package 1]])))

;; 1. Guard against accidental cycles
(dag/add-edge build-dag :package :checkout 1)
;; => nil

;; 2. Compute parallel execution waves (each wave can run concurrently)
(dag/topological-generations build-dag)
;; => [[:checkout] [:deps] [:compile :lint] [:unit-test :bundle] [:package]]

;; 3. Critical path determining total build time
(dag/longest-path build-dag)
;; => {:nodes [:checkout :deps :compile :unit-test :package], :weight 26}

;; 4. Remove redundant transitive edges for a cleaner dependency graph
(def minimal (tx/transitive-reduction (dag/to-graph build-dag)))
(jaal/has-edge? minimal :checkout :package)
;; => false
```

## 2. Resilient Multi-Objective Routing (`jaal.pathfinding`)

Combine custom weight algebras (optimize latency first, then monetary cost), Yen's K-shortest fallback routes, and Suurballe's edge-disjoint backup paths:

```clojure
(require '[jaal.core :as jaal]
         '[jaal.pathfinding :as pf]
         '[jaal.transform :as tx])

(def wan
  (jaal/from-edges
   :directed
   [[:nyc :chi {:ms 20 :usd 4}]
    [:chi :sfo {:ms 35 :usd 5}]
    [:nyc :dal {:ms 28 :usd 2}]
    [:dal :sfo {:ms 27 :usd 2}]
    [:nyc :sfo {:ms 65 :usd 1}]]))

;; Lexicographical algebra: minimize :ms, break ties by :usd
(def latency-first
  {:zero    {:ms 0 :usd 0}
   :add     (fn [a b] {:ms (+ (:ms a) (:ms b)) :usd (+ (:usd a) (:usd b))})
   :compare (fn [a b] (compare [(:ms a) (:usd a)] [(:ms b) (:usd b)]))})

(pf/dijkstra wan :nyc :sfo latency-first)
;; => {:nodes [:nyc :dal :sfo], :weight {:ms 55, :usd 4}}

;; Compare scalar-weighted backup routes (Yen's K-shortest & Suurballe edge-disjoint)
(def wan-ms (tx/map-edges wan :ms))

(pf/k-shortest-paths wan-ms :nyc :sfo 3)
;; => [{:nodes [:nyc :chi :sfo], :weight 55}
;;     {:nodes [:nyc :dal :sfo], :weight 55}
;;     {:nodes [:nyc :sfo], :weight 65}]

(pf/suurballe wan-ms :nyc :sfo)
;; => [{:nodes [:nyc :chi :sfo], :weight 55}
;;     {:nodes [:nyc :dal :sfo], :weight 55}]
```

## 3. Network Resilience & Bottleneck Audit (`jaal.connectivity` + `jaal.flow` + `jaal.centrality`)

Audit an undirected network for single points of failure, pairwise cut capacity, and traffic-concentrating bottlenecks:

```clojure
(require '[jaal.core :as jaal]
         '[jaal.connectivity :as conn]
         '[jaal.flow :as flow]
         '[jaal.centrality :as cent])

(def backbone
  (jaal/from-edges
   :undirected
   [[:us-w :us-c 10] [:us-w :us-e 8] [:us-c :us-e 10]
    [:us-e :eu-w 5]                                    ;; transatlantic bridge
    [:eu-w :eu-c 12] [:eu-w :eu-n 7] [:eu-c :eu-n 12]]))

;; 1. Single points of failure
(conn/bridges-and-articulation-points backbone)
;; => {:bridges [[:us-e :eu-w]], :articulation-points #{:us-e :eu-w}}

;; 2. All-pairs minimum cut capacities via Gomory-Hu tree
(def cut-tree (flow/gomory-hu-tree backbone))
(flow/min-cut-query cut-tree :us-w :eu-c) ;; => 5   (limited by transatlantic link)
(flow/min-cut-query cut-tree :us-w :us-e) ;; => 18  (redundant regional paths)

;; 3. Top traffic-concentration nodes by betweenness centrality
(->> (cent/betweenness backbone)
     (sort-by val >)
     (take 2)
     (map first)
     set)
;; => #{:us-e :eu-w}
```

## 4. Community Benchmarking & Cluster DOT Export (`jaal.generator.random` + `jaal.community` + `jaal.render.dot`)

Generate a synthetic Stochastic Block Model (SBM) with known planted communities, compare detectors via modularity and NMI, and export the detected communities as Graphviz cluster subgraphs:

```clojure
(require '[jaal.generator.random :as rng-gen]
         '[jaal.community :as comm]
         '[jaal.render.dot :as dot])

;; 3 planted blocks of 10 nodes each (dense inside, sparse across)
(def sbm (rng-gen/sbm 30 3 0.65 0.03 {:seed 42}))

(def p-leiden  (comm/leiden sbm {:seed 42}))
(def p-louvain (comm/louvain sbm {:seed 42}))
(def p-infomap (comm/infomap sbm {:seed 42}))

{:leiden-q     (comm/modularity sbm p-leiden)
 :louvain-q    (comm/modularity sbm p-louvain)
 :infomap-q    (comm/modularity sbm p-infomap)
 :leiden-vs-louvain-nmi (comm/nmi p-leiden p-louvain)}
;; => {:leiden-q ~0.581, :louvain-q ~0.581, :infomap-q ~0.513, :leiden-vs-louvain-nmi 1.0}

;; Export communities as Graphviz cluster subgraphs
(def clusters
  (for [[cid members] (:communities p-leiden)]
    {:id    (str "cluster_" cid)
     :label (str "Community " cid)
     :nodes (sort members)}))

(dot/to-dot sbm {:graph-name "SBM" :subgraphs clusters})
```

## 5. Maze Generation, Solving & Unicode Rendering (`jaal.generator.maze` + `jaal.pathfinding` + `jaal.render.ascii`)

Generate a reproducible perfect maze, solve it from top-left (`0`) to bottom-right (`17`), and render the solution in Unicode box-drawing characters:

```clojure
(require '[jaal.generator.maze :as maze]
         '[jaal.pathfinding :as pf]
         '[jaal.render.ascii :as ascii])

(def m   (maze/recursive-backtracker 3 6 {:seed 42}))
(def sol (pf/shortest-path-unweighted (:graph m) 0 17))

(println (ascii/maze->ascii m {:style :unicode
                               :start 0
                               :goal  17
                               :path  (:nodes sol)}))
```

Rendered output:

```text
┌───┬───────────────────┐
│ S │             ·   · │
│   ├───────┬───╴   ╷   │
│ · │ ·   · │ ·   · │ · │
│   ╵   ╷   ╵   ┌───┘   │
│ ·   · │ ·   · │     E │
└───────┴───────┴───────┘
```
