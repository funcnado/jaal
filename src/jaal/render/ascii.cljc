(ns jaal.render.ascii
  "ASCII and Unicode box-drawing terminal renderers for mazes, 2D grids, and
   general graphs (`Graph`, `DAG`, `MultiGraph`).

   100% pure `.cljc` string generation — zero dependencies."
  (:require [clojure.string :as str]
            [jaal.dag :as dag]
            [jaal.model :as model]
            [jaal.multi.model :as multi]))

;; =============================================================================
;; Maze Renderer (ASCII & Unicode Box-Drawing)
;; =============================================================================

(defn- cell-id [r c cols] (+ (* r cols) c))

(def ^:private box-chars
  "Unicode box-drawing junction lookup indexed by 4-bit mask `[N E S W]`."
  {0  " "  1  "╵"  2  "╶"  3  "└"
   4  "╷"  5  "│"  6  "┌"  7  "├"
   8  "╴"  9  "┘" 10  "─" 11  "┴"
   12 "┐" 13  "┤" 14  "┬" 15  "┼"})

(defn- h-wall?
  "True if a horizontal wall exists above cell `(r, c)` (r in 0..rows, c in 0..cols-1)."
  [g rows cols r c]
  (cond
    (or (zero? r) (= r rows)) true
    :else (not (model/has-edge? g (cell-id (dec r) c cols) (cell-id r c cols)))))

(defn- v-wall?
  "True if a vertical wall exists to the left of cell `(r, c)` (r in 0..rows-1, c in 0..cols)."
  [g _rows cols r c]
  (cond
    (or (zero? c) (= c cols)) true
    :else (not (model/has-edge? g (cell-id r (dec c) cols) (cell-id r c cols)))))

(defn- unicode-junction
  [g rows cols r c]
  (let [n? (and (pos? r) (v-wall? g rows cols (dec r) c))
        e? (and (< c cols) (h-wall? g rows cols r c))
        s? (and (< r rows) (v-wall? g rows cols r c))
        w? (and (pos? c) (h-wall? g rows cols r (dec c)))
        mask (+ (if n? 1 0) (if e? 2 0) (if s? 4 0) (if w? 8 0))]
    (get box-chars mask "+")))

(defn maze->ascii
  "Renders a maze map `{:graph g :rows rows :cols cols}` (from `jaal.generator.maze`
   or `jaal.grid`) as an ASCII or Unicode box-drawing string.

   `opts` (optional map):
   - `:style`   — `:ascii` (default) or `:unicode`
   - `:path`    — optional collection of cell IDs to highlight along a solution path
   - `:start`   — optional start cell ID (rendered as `S`)
   - `:goal`    — optional goal cell ID (rendered as `E`)
   - `:cell-fn` — optional `(fn [cell-id])` returning a 1-char string for cell interior"
  ([maze] (maze->ascii maze {}))
  ([{:keys [graph rows cols]} opts]
   (if (or (<= rows 0) (<= cols 0))
     ""
     (let [uni?      (= :unicode (get opts :style :ascii))
           path-set  (set (:path opts))
           start-id  (:start opts)
           goal-id   (:goal opts)
           cell-fn   (:cell-fn opts)
           h-seg     (if uni? "───" "---")
           v-bar     (if uni? "│" "|")
           path-mark (if uni? "·" "*")
           cell-str  (fn [id]
                       (cond
                         cell-fn               (str " " (cell-fn id) " ")
                         (= id start-id)       " S "
                         (= id goal-id)        " E "
                         (contains? path-set id) (str " " path-mark " ")
                         :else                 "   "))
           lines     (mapcat
                      (fn [r]
                        (let [h-row (str/join
                                     (for [c (range (inc cols))]
                                       (let [junc (if uni?
                                                    (unicode-junction graph rows cols r c)
                                                    "+")
                                             seg  (when (< c cols)
                                                    (if (h-wall? graph rows cols r c)
                                                      h-seg
                                                      "   "))]
                                         (str junc seg))))]
                          (if (< r rows)
                            [h-row
                             (str/join
                              (for [c (range (inc cols))]
                                (let [wall (if (v-wall? graph rows cols r c) v-bar " ")
                                      body (when (< c cols)
                                             (cell-str (cell-id r c cols)))]
                                  (str wall body))))]
                            [h-row])))
                      (range (inc rows)))]
       (str/join "\n" lines)))))

;; =============================================================================
;; 2D Grid & General Graph ASCII Renderers
;; =============================================================================

(defn grid->ascii
  "Renders a `jaal.grid` map `{:graph g :rows r :cols c}` as a compact 2D
   character grid. `opts`: `:cell-fn` (default `(fn [val] (if (nil? val) \".\" (str val)))`)."
  ([grid-map] (grid->ascii grid-map {}))
  ([{:keys [graph rows cols]} opts]
   (if (or (<= rows 0) (<= cols 0))
     ""
     (let [cell-fn (get opts :cell-fn (fn [v] (if (nil? v) "." (str v))))]
       (str/join "\n"
                 (for [r (range rows)]
                   (str/join " "
                             (for [c (range cols)]
                               (cell-fn (model/node-data graph (cell-id r c cols)))))))))))

(defn graph->ascii
  "Renders a human-readable ASCII adjacency summary of a `Graph`, `DAG`, or
   `MultiGraph`."
  ([g] (graph->ascii g {}))
  ([g opts]
   (cond
     (dag/dag? g)
     (graph->ascii (dag/to-graph g) (assoc opts :title (get opts :title "DAG")))

     (multi/multigraph? g)
     (let [dir?  (multi/directed? g)
           arrow (if dir? "->" "--")
           title (get opts :title (str (if dir? "Directed" "Undirected")
                                       " MultiGraph (V=" (multi/order g)
                                       ", E=" (multi/edge-count g) ")"))
           rows  (for [u (multi/nodes g)]
                   (let [succs (multi/successors g u)
                         parts (map (fn [{:keys [node edge-id data]}]
                                      (str node " (#" edge-id
                                           (when (some? data) (str ":" data)) ")"))
                                    succs)]
                     (str "  " u " " arrow " [" (str/join ", " parts) "]")))]
       (str/join "\n" (cons title rows)))

     :else
     (let [dir?  (model/directed? g)
           arrow (if dir? "->" "--")
           title (get opts :title (str (if dir? "Directed" "Undirected")
                                       " Graph (V=" (model/order g)
                                       ", E=" (model/edge-count g) ")"))
           rows  (for [u (keys (:nodes g))]
                   (let [nbrs  (get-in g [:out-edges u] {})
                         parts (map (fn [[v w]]
                                      (if (some? w) (str v "(" w ")") (str v)))
                                    nbrs)]
                     (str "  " u " " arrow " [" (str/join ", " parts) "]")))]
       (str/join "\n" (cons title rows))))))
