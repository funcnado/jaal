(ns jaal.generator-test
  (:require [clojure.math :as math]
            [clojure.test :refer [deftest is testing]]
            [jaal.core :as jaal]
            [jaal.generator.classic :as classic]
            [jaal.generator.maze :as maze]
            [jaal.generator.random :as random]
            [jaal.grid :as grid]
            [jaal.property :as prop]))

;; =============================================================================
;; Classic Graph Generators
;; =============================================================================

(deftest classic-generators-test
  (testing "basic families: empty, complete, path, cycle, star, wheel, K_{m,n}, grid-2d"
    (is (= 5 (jaal/order (classic/empty-graph 5))))
    (is (= 0 (jaal/edge-count (classic/empty-graph 5))))
    (is (prop/complete? (classic/complete 5)))
    (is (= 20 (jaal/edge-count (classic/complete 5 {:kind :directed}))))
    (is (prop/tree? (classic/path 6)))
    (is (prop/regular? (classic/cycle-graph 6) 2))
    (is (= 0 (jaal/order (classic/cycle-graph 2))))
    (is (prop/tree? (classic/star 6)))
    (is (= 10 (jaal/edge-count (classic/wheel 6))))
    (is (prop/bipartite? (classic/complete-bipartite 3 4)))
    (is (= 12 (jaal/edge-count (classic/complete-bipartite 3 4))))
    (let [g (classic/grid-2d 3 4)]
      (is (= 12 (jaal/order g)))
      (is (= 17 (jaal/edge-count g)))
      (is (prop/bipartite? g))
      (is (prop/planar? g))))

  (testing "trees: binary-tree, kary-tree, complete-kary, caterpillar"
    (let [bt  (classic/binary-tree 3)
          kt  (classic/kary-tree 2 {:arity 3})
          ck  (classic/complete-kary 10 {:arity 3})
          cat (classic/caterpillar 9 {:spine-length 4})]
      (is (= 15 (jaal/order bt)))
      (is (= 13 (jaal/order kt)))
      (is (= 10 (jaal/order ck)))
      (is (= 9 (jaal/order cat)))
      (doseq [t [bt kt ck cat (classic/kary-tree 3 {:arity 1}) (classic/kary-tree 0)]]
        (is (prop/tree? t)))))

  (testing "hypercube, ladders, friendship, windmill, book, crown, turan, lollipop, barbell"
    (let [q4  (classic/hypercube 4)
          l5  (classic/ladder 5)
          cl5 (classic/circular-ladder 5)
          ml4 (classic/mobius-ladder 4)
          f4  (classic/friendship 4)
          wd  (classic/windmill 4 3)
          bk  (classic/book 4)
          cr  (classic/crown 4)
          tur (classic/turan 6 3)
          lol (classic/lollipop 4 3)
          bar (classic/barbell 4 2)]
      (is (= 16 (jaal/order q4)))
      (is (prop/regular? q4 4))
      (is (prop/bipartite? q4))
      (is (= 10 (jaal/order l5)))
      (is (= 13 (jaal/edge-count l5)))
      (is (= 10 (jaal/order cl5)))
      (is (prop/regular? cl5 3))
      (is (= cl5 (classic/prism 5)))
      (is (= 8 (jaal/order ml4)))
      (is (prop/regular? ml4 3))
      (is (= 9 (jaal/order f4)))
      (is (= 12 (jaal/edge-count f4)))
      (is (= 10 (jaal/order wd)))
      (is (= 18 (jaal/edge-count wd)))
      (is (= 10 (jaal/order bk)))
      (is (= 13 (jaal/edge-count bk)))
      (is (= 8 (jaal/order cr)))
      (is (prop/regular? cr 3))
      (is (prop/bipartite? cr))
      (is (= 6 (jaal/order tur)))
      (is (= 12 (jaal/edge-count tur)))
      (is (= 7 (jaal/order lol)))
      (is (= 9 (jaal/edge-count lol)))
      (is (= 10 (jaal/order bar)))
      (is (= 15 (jaal/edge-count bar)))))

  (testing "Platonic solids & famous named graphs (exact properties + planarity!)"
    (let [tet  (classic/tetrahedron)
          cub  (classic/cube)
          oct  (classic/octahedron)
          dod  (classic/dodecahedron)
          ico  (classic/icosahedron)
          pet  (classic/petersen)
          sedg (classic/sedgewick-maze)
          tut  (classic/tutte)]
      (is (and (= 4 (jaal/order tet)) (= 6 (jaal/edge-count tet)) (prop/regular? tet 3)))
      (is (and (= 8 (jaal/order cub)) (= 12 (jaal/edge-count cub)) (prop/regular? cub 3)))
      (is (and (= 6 (jaal/order oct)) (= 12 (jaal/edge-count oct)) (prop/regular? oct 4)))
      ;; Dodecahedron: 20 nodes, 30 edges, 3-regular, planar with 12 PENTAGONAL faces!
      (is (and (= 20 (jaal/order dod)) (= 30 (jaal/edge-count dod)) (prop/regular? dod 3)))
      (let [dod-faces (prop/embedding-faces (prop/planar-embedding dod))]
        (is (= 12 (count dod-faces)))
        (is (every? #(= 5 (count %)) dod-faces)))
      ;; Icosahedron: 12 nodes, 30 edges, 5-regular, planar with 20 TRIANGULAR faces!
      (is (and (= 12 (jaal/order ico)) (= 30 (jaal/edge-count ico)) (prop/regular? ico 5)))
      (let [ico-faces (prop/embedding-faces (prop/planar-embedding ico))]
        (is (= 20 (count ico-faces)))
        (is (every? #(= 3 (count %)) ico-faces)))
      ;; Petersen: 10 nodes, 15 edges, 3-regular, non-planar K3,3
      (is (and (= 10 (jaal/order pet)) (= 15 (jaal/edge-count pet)) (not (prop/planar? pet))))
      ;; Sedgewick maze: 8 nodes, 10 edges
      (is (and (= 8 (jaal/order sedg)) (= 10 (jaal/edge-count sedg))))
      ;; Tutte: 46 nodes, 69 edges, 3-regular, planar!
      (is (and (= 46 (jaal/order tut)) (= 69 (jaal/edge-count tut))
               (prop/regular? tut 3) (prop/planar? tut))))))

;; =============================================================================
;; 2D Grid & Toroidal Grid Builder
;; =============================================================================

(deftest grid-test
  (testing "standard, obstacle-avoiding, queen, knight, and toroidal grids"
    (let [raw [[0 0 1]
               [0 1 0]
               [0 0 0]]
          gm  (grid/from-2d raw {:can-move? (grid/avoiding 1)})
          g   (grid/to-graph gm)]
      (is (= 9 (jaal/order g)))
      (is (= 1 (grid/get-cell gm 0 2)))
      (is (nil? (grid/get-cell gm 5 5)))
      (is (contains? #{2 4} (grid/find-node gm #(= % 1))))
      ;; Wall cell (0,2)=id 2 has degree 0; open cells connected around it
      (is (= 0 (jaal/out-degree g 2)))
      (is (jaal/has-edge? g 0 1))
      (is (not (jaal/has-edge? g 1 2))))
    ;; Toroidal 4x4 rook grid is 4-regular (every cell wraps cleanly)
    (let [tor (grid/from-2d (repeat 4 (repeat 4 \.))
                            {:topology :rook :toroidal? true :can-move? (grid/walkable \.)})]
      (is (prop/regular? (grid/to-graph tor) 4)))
    ;; Queen, bishop, knight, including predicate, and custom weight-fn
    (let [q3  (grid/from-2d (repeat 3 (repeat 3 :a))
                            {:topology :queen :can-move? (grid/including #{:a :b})
                             :weight-fn (fn [_ _] 5)})
          k3  (grid/from-2d (repeat 3 (repeat 3 1)) {:topology :knight})
          b3  (grid/from-2d (repeat 3 (repeat 3 1)) {:topology :bishop})]
      ;; Center cell 4 in 3x3 queen has degree 8; in knight has degree 0; in bishop has degree 4
      (is (= 8 (jaal/out-degree (grid/to-graph q3) 4)))
      (is (= 5 (jaal/edge-data (grid/to-graph q3) 4 0)))
      (is (= 0 (jaal/out-degree (grid/to-graph k3) 4)))
      (is (= 4 (jaal/out-degree (grid/to-graph b3) 4))))
    ;; Distances & error handling
    (is (= 4 (grid/manhattan-distance 0 8 3)))
    (is (= 2 (grid/chebyshev-distance 0 8 3)))
    (is (< (abs (- (grid/octile-distance 0 8 3) (* 2 (math/sqrt 2.0)))) 1e-9))
    (is (= 2 (grid/toroidal-manhattan-distance 0 8 3 3)))
    (is (= 1 (grid/toroidal-chebyshev-distance 0 8 3 3)))
    (is (< (abs (- (grid/toroidal-octile-distance 0 8 3 3) (math/sqrt 2.0))) 1e-9))
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                          #"topology"
                          (grid/from-2d [[1]] {:topology :bogus})))))

;; =============================================================================
;; Random & Block/Matrix Generators
;; =============================================================================

(deftest random-generators-test
  (testing "classical random models + deterministic :seed"
    (let [gnp1 (random/erdos-renyi-gnp 12 0.3 {:seed 42})
          gnp2 (random/erdos-renyi-gnp 12 0.3 {:seed 42})
          gnm  (random/erdos-renyi-gnm 10 15 {:seed 7})
          ba   (random/barabasi-albert 15 2 {:seed 9})
          ws   (random/watts-strogatz 12 4 0.25 {:seed 11})
          rt   (random/random-tree 12 {:seed 13})
          reg  (random/random-regular 10 3 {:seed 17})
          cfg  (random/configuration-model [2 2 2 2 2 2] {:seed 19})
          pl   (random/power-law-graph 15 {:seed 23})
          geo  (random/geometric 12 0.45 {:seed 29})
          geo3 (random/geometric-nd 10 0.5 3 {:seed 31})
          wax  (random/waxman 12 {:seed 37})]
      (is (= gnp1 gnp2))
      (is (= 10 (jaal/order gnm)))
      (is (= 15 (jaal/edge-count gnm)))
      ;; BA with m=2 starts with K3 (3 edges) + 12*2 = 27 edges
      (is (= 15 (jaal/order ba)))
      (is (= 27 (jaal/edge-count ba)))
      ;; WS preserves total edge count (12 * 4 / 2 = 24)
      (is (= 12 (jaal/order ws)))
      (is (= 24 (jaal/edge-count ws)))
      (is (prop/tree? rt))
      (is (prop/regular? reg 3))
      (is (nil? (random/random-regular 5 3)))
      (is (= 6 (jaal/order cfg)))
      (is (= 15 (jaal/order pl)))
      (is (= 2 (count (jaal/node-data geo 0))))
      (is (= 3 (count (jaal/node-data geo3 0))))
      (is (= 12 (jaal/order wax)))))

  (testing "block & matrix models: SBM, DCSBM, HSBM, Kronecker, R-MAT"
    (let [{g-sbm :graph comms :communities} (random/sbm-with-labels 12 3 0.9 0.05 {:seed 1})
          g-sbm2  (random/sbm 12 3 0.9 0.05 {:seed 1})
          {g-dc :graph} (random/dcsbm 12 3 0.8 0.05 {:seed 2})
          {g-hs :graph} (random/hsbm 16 2 [0.9 0.3 0.05] {:seed 3})
          g-kron  (random/kronecker 4 [[0.9 0.5] [0.5 0.1]] {:seed 4})
          g-kron3 (random/kronecker-general 2 [[0.9 0.2 0.1] [0.2 0.9 0.2] [0.1 0.2 0.9]] {:seed 5})
          g-rmat  (random/rmat 4 30 {:seed 6})]
      (is (= g-sbm g-sbm2))
      (is (= 12 (jaal/order g-sbm) (count comms)))
      (is (= 12 (jaal/order g-dc)))
      (is (= 16 (jaal/order g-hs)))
      (is (= 16 (jaal/order g-kron)))
      (is (= 9 (jaal/order g-kron3)))
      (is (= 16 (jaal/order g-rmat)))
      (is (jaal/directed? g-rmat))
      (is (<= (jaal/edge-count g-rmat) 30)))))

;; =============================================================================
;; All 12 Perfect Maze Generators
;; =============================================================================

(deftest maze-generators-test
  (testing "all 12 maze algorithms produce valid spanning trees & respect :seed"
    (let [algos [maze/binary-tree
                 maze/sidewinder
                 maze/recursive-backtracker
                 maze/hunt-and-kill
                 maze/aldous-broder
                 maze/wilson
                 maze/kruskal
                 maze/prim-simplified
                 maze/prim-true
                 maze/ellers
                 maze/growing-tree
                 maze/recursive-division]]
      (doseq [f algos]
        (let [m1 (f 5 6 {:seed 42})
              m2 (f 5 6 {:seed 42})
              m0 (f 0 5 {:seed 1})
              m1x1 (f 1 1 {:seed 1})]
          (is (= m1 m2))
          (is (= 30 (jaal/order (:graph m1))))
          (is (= 29 (jaal/edge-count (:graph m1))))
          (is (prop/tree? (:graph m1)))
          (is (= 0 (jaal/order (:graph m0))))
          (is (prop/tree? (:graph m1x1))))))

    (testing "binary-tree biases and growing-tree selection modes"
      (doseq [bias [:ne :nw :se :sw]]
        (is (prop/tree? (:graph (maze/binary-tree 4 4 {:bias bias :seed 7})))))
      (doseq [sel [:newest :oldest :random :middle :newest-random]]
        (is (prop/tree? (:graph (maze/growing-tree 4 4 {:selection sel :seed 7})))))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"bias"
                            (maze/binary-tree 3 3 {:bias :up})))
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
                            #"selection"
                            (maze/growing-tree 3 3 {:selection :bogus}))))))
