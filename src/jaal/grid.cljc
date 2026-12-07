(ns jaal.grid
  "2D Grid & Toroidal Grid graph builders with customizable topologies
   (orthogonal/rook, diagonal/bishop, 8-way/queen, knight, or custom offsets),
   walkability predicates, edge weight functions, and distance heuristics."
  (:require [clojure.math :as math]
            [jaal.model :as model]))

;; =============================================================================
;; Coordinates & Topologies
;; =============================================================================

(defn coord->id
  "Converts `(row, col)` to linear node ID `row * cols + col`."
  [row col cols]
  (+ (* row cols) col))

(defn id->coord
  "Converts linear node ID `id` to `[row col]`."
  [id cols]
  [(quot id cols) (rem id cols)])

(def rook
  "4-way orthogonal neighbor offsets `[dr dc]`."
  [[-1 0] [1 0] [0 -1] [0 1]])

(def bishop
  "4-way diagonal neighbor offsets `[dr dc]`."
  [[-1 -1] [-1 1] [1 -1] [1 1]])

(def queen
  "8-way (orthogonal + diagonal) neighbor offsets `[dr dc]`."
  (into rook bishop))

(def knight
  "8-way chess knight L-move offsets `[dr dc]`."
  [[-2 -1] [-2 1] [-1 -2] [-1 2] [1 -2] [1 2] [2 -1] [2 1]])

;; =============================================================================
;; Walkability Predicates
;; =============================================================================

(defn always
  "Predicate permitting movement between any two cells."
  []
  (fn [_from _to] true))

(defn avoiding
  "Predicate permitting movement whenever neither cell equals `wall-val`."
  [wall-val]
  (fn [from to] (and (not= from wall-val) (not= to wall-val))))

(defn walkable
  "Predicate permitting movement only between cells equal to `open-val`."
  [open-val]
  (fn [from to] (and (= from open-val) (= to open-val))))

(defn including
  "Predicate permitting movement only between cells in `valid-set`."
  [valid-vals]
  (let [s (set valid-vals)]
    (fn [from to] (and (contains? s from) (contains? s to)))))

;; =============================================================================
;; Distance Heuristics (Standard & Toroidal)
;; =============================================================================

(defn manhattan-distance
  "Manhattan (L1) distance between grid node IDs `u` and `v`."
  [u v cols]
  (let [[r1 c1] (id->coord u cols)
        [r2 c2] (id->coord v cols)]
    (+ (abs (- r1 r2)) (abs (- c1 c2)))))

(defn chebyshev-distance
  "Chebyshev (L-infinity) distance between grid node IDs `u` and `v`."
  [u v cols]
  (let [[r1 c1] (id->coord u cols)
        [r2 c2] (id->coord v cols)]
    (max (abs (- r1 r2)) (abs (- c1 c2)))))

(defn octile-distance
  "Octile distance (8-way movement with diagonal cost sqrt(2))."
  [u v cols]
  (let [[r1 c1] (id->coord u cols)
        [r2 c2] (id->coord v cols)
        dr      (abs (- r1 r2))
        dc      (abs (- c1 c2))
        dmin    (min dr dc)
        dmax    (max dr dc)]
    (+ (* dmin (math/sqrt 2.0)) (- dmax dmin))))

(defn- wrap-delta
  [a b size]
  (let [d (abs (- a b))]
    (min d (- size d))))

(defn toroidal-manhattan-distance
  "Toroidal Manhattan distance wrapping around `rows` and `cols`."
  [u v rows cols]
  (let [[r1 c1] (id->coord u cols)
        [r2 c2] (id->coord v cols)]
    (+ (wrap-delta r1 r2 rows) (wrap-delta c1 c2 cols))))

(defn toroidal-chebyshev-distance
  "Toroidal Chebyshev distance wrapping around `rows` and `cols`."
  [u v rows cols]
  (let [[r1 c1] (id->coord u cols)
        [r2 c2] (id->coord v cols)]
    (max (wrap-delta r1 r2 rows) (wrap-delta c1 c2 cols))))

(defn toroidal-octile-distance
  "Toroidal Octile distance wrapping around `rows` and `cols`."
  [u v rows cols]
  (let [[r1 c1] (id->coord u cols)
        [r2 c2] (id->coord v cols)
        dr      (wrap-delta r1 r2 rows)
        dc      (wrap-delta c1 c2 cols)
        dmin    (min dr dc)
        dmax    (max dr dc)]
    (+ (* dmin (math/sqrt 2.0)) (- dmax dmin))))

;; =============================================================================
;; Grid & Toroidal Grid Builder
;; =============================================================================

(defn- resolve-topology
  [topo]
  (cond
    (sequential? topo) topo
    (= topo :rook)     rook
    (= topo :bishop)   bishop
    (= topo :queen)    queen
    (= topo :knight)   knight
    :else (throw (ex-info (str "Unknown grid :topology: " (pr-str topo))
                          {:topology topo}))))

(defn from-2d
  "Builds a grid graph map `{:graph <Graph> :rows r :cols c :toroidal? bool}`
   from a 2D sequence of rows `grid-2d` (each cell value becomes its node data).

   `opts` (optional map):
   - `:kind`      — `:undirected` (default) or `:directed`
   - `:topology`  — `:rook` (default), `:bishop`, `:queen`, `:knight`, or a
                    custom seq of `[dr dc]` offsets
   - `:toroidal?` — wrap edges around grid boundaries (default `false`)
   - `:can-move?` — `(fn [from-val to-val])` predicate (default `(always)`)
   - `:weight-fn` — `(fn [from-val to-val])` edge weight (default `(constantly 1)`)"
  ([grid-2d]
   (from-2d grid-2d {}))
  ([grid-2d opts]
   (let [kind      (get opts :kind :undirected)
         offsets   (resolve-topology (get opts :topology :rook))
         toroidal? (boolean (get opts :toroidal? false))
         can-move? (get opts :can-move? (always))
         weight-fn (get opts :weight-fn (constantly 1))
         rows-vec  (mapv vec grid-2d)
         rows      (count rows-vec)
         cols      (if (pos? rows) (count (first rows-vec)) 0)]
     (if (or (zero? rows) (zero? cols))
       {:graph (model/new-graph kind) :rows rows :cols cols :toroidal? toroidal?}
       (let [g0 (reduce (fn [g r]
                          (reduce (fn [g2 c]
                                    (model/add-node g2
                                                    (coord->id r c cols)
                                                    (get-in rows-vec [r c])))
                                  g
                                  (range cols)))
                        (model/new-graph kind)
                        (range rows))
             g1 (reduce (fn [g r]
                          (reduce (fn [g2 c]
                                    (let [u    (coord->id r c cols)
                                          uval (get-in rows-vec [r c])]
                                      (reduce (fn [g3 [dr dc]]
                                                (let [nr (if toroidal? (mod (+ r dr) rows) (+ r dr))
                                                      nc (if toroidal? (mod (+ c dc) cols) (+ c dc))]
                                                  (if (and (>= nr 0) (< nr rows)
                                                           (>= nc 0) (< nc cols))
                                                    (let [v    (coord->id nr nc cols)
                                                          vval (get-in rows-vec [nr nc])]
                                                      (if (and (not= u v) (can-move? uval vval))
                                                        (model/add-edge g3 u v (weight-fn uval vval))
                                                        g3))
                                                    g3)))
                                              g2
                                              offsets)))
                                  g
                                  (range cols)))
                        g0
                        (range rows))]
         {:graph g1 :rows rows :cols cols :toroidal? toroidal?})))))

(defn to-graph
  "Extracts the underlying `Graph` from a grid builder result."
  [grid-map]
  (:graph grid-map))

(defn get-cell
  "Returns the cell data at `(row, col)` in `grid-map`, or `nil` if out of bounds."
  [{:keys [graph rows cols]} row col]
  (when (and (>= row 0) (< row rows) (>= col 0) (< col cols))
    (model/node-data graph (coord->id row col cols))))

(defn find-node
  "Returns the first node ID in `grid-map` whose cell data satisfies `pred`, or `nil`."
  [{:keys [graph]} pred]
  (some (fn [[id data]] (when (pred data) id)) (:nodes graph)))
