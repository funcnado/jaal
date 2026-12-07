(ns jaal.render.dot
  "Graphviz DOT format exporter for `Graph`, `DAG`, and `MultiGraph`.

   100% pure `.cljc` string generation — zero dependencies."
  (:require [clojure.string :as str]
            [jaal.dag :as dag]
            [jaal.multi.model :as multi]))

(defn- escape-dot
  [s]
  (-> (str s)
      (str/replace "\\" "\\\\")
      (str/replace "\"" "\\\"")
      (str/replace "\n" "\\n")))

(defn- quote-id
  [id]
  (let [s (if (keyword? id) (name id) (str id))]
    (if (re-matches #"[A-Za-z_][A-Za-z0-9_]*" s)
      s
      (str "\"" (escape-dot s) "\""))))

(defn- format-attrs
  [attrs]
  (let [entries (keep (fn [[k v]]
                        (when (some? v)
                          (str (name k) "=\"" (escape-dot v) "\"")))
                      attrs)]
    (if (seq entries)
      (str " [" (str/join ", " entries) "]")
      "")))

(defn- extract-graph-parts
  [g-or-dag-or-multi]
  (cond
    (dag/dag? g-or-dag-or-multi)
    (extract-graph-parts (dag/to-graph g-or-dag-or-multi))

    (multi/multigraph? g-or-dag-or-multi)
    {:kind  (multi/kind g-or-dag-or-multi)
     :nodes (:nodes g-or-dag-or-multi)
     :edges (mapv (fn [{:keys [from to data]}] [from to data])
                  (multi/all-edges g-or-dag-or-multi))}

    :else
    (let [dir?  (= :directed (:kind g-or-dag-or-multi))
          edges (if dir?
                  (for [[u nbrs] (:out-edges g-or-dag-or-multi)
                        [v w]    nbrs]
                    [u v w])
                  (loop [entries (seq (:out-edges g-or-dag-or-multi))
                         seen    #{}
                         acc     []]
                    (if-let [[u nbrs] (first entries)]
                      (let [[s' a'] (reduce-kv (fn [[s a] v w]
                                                 (let [k (hash-set u v)]
                                                   (if (contains? s k)
                                                     [s a]
                                                     [(conj s k) (conj a [u v w])])))
                                               [seen acc]
                                               nbrs)]
                        (recur (next entries) s' a'))
                      acc)))]
      {:kind  (:kind g-or-dag-or-multi)
       :nodes (:nodes g-or-dag-or-multi)
       :edges (vec edges)})))

(defn- edge-highlighted?
  [hl-edges dir? u v]
  (when (seq hl-edges)
    (or (contains? hl-edges [u v])
        (contains? hl-edges (hash-set u v))
        (and (not dir?) (contains? hl-edges [v u])))))

(defn to-dot
  "Serializes a `Graph`, `DAG`, or `MultiGraph` to a Graphviz DOT string.

   `opts` (optional map):
   - `:graph-name`      — DOT graph identifier (default `\"G\"`)
   - `:rankdir`         — layout direction e.g. `\"LR\"`, `\"TB\"`
   - `:graph-attrs`     — map of top-level graph attributes
   - `:node-label`      — `(fn [id data])` returning display label string
   - `:edge-label`      — `(fn [u v data])` returning edge label string (or `nil`)
   - `:node-attrs`      — `(fn [id data])` returning attribute map
   - `:edge-attrs`      — `(fn [u v data])` returning attribute map
   - `:highlight-nodes` — set of node IDs to highlight
   - `:highlight-edges` — set of `[u v]` or `#{u v}` pairs to highlight
   - `:highlight-color` — color string for highlighted elements (default `\"#ef4444\"`)
   - `:subgraphs`       — seq of `{:id name, :label str, :nodes [...], :attrs {...}}`"
  ([g] (to-dot g {}))
  ([g opts]
   (let [{:keys [kind nodes edges]} (extract-graph-parts g)
         dir?       (= :directed kind)
         header     (if dir? "digraph" "graph")
         conn       (if dir? " -> " " -- ")
         gname      (get opts :graph-name "G")
         hl-nodes   (set (:highlight-nodes opts))
         hl-edges   (set (:highlight-edges opts))
         hl-color   (get opts :highlight-color "#ef4444")
         node-label (get opts :node-label (fn [id data] (if (some? data) (str data) (if (keyword? id) (name id) (str id)))))
         edge-label (get opts :edge-label (fn [_ _ data] (when (some? data) (str data))))
         node-attrs (get opts :node-attrs (fn [_ _] {}))
         edge-attrs (get opts :edge-attrs (fn [_ _ _] {}))
         top-lines  (concat [(str header " " (quote-id gname) " {")]
                            (when-let [rd (:rankdir opts)]
                              [(str "  rankdir=\"" (escape-dot rd) "\";")])
                            (for [[k v] (:graph-attrs opts)]
                              (str "  " (name k) "=\"" (escape-dot v) "\";")))
         sub-lines  (mapcat
                     (fn [{:keys [id label attrs] sub-nodes :nodes}]
                       (concat [(str "  subgraph " (quote-id (or id "cluster_0")) " {")]
                               (when label
                                 [(str "    label=\"" (escape-dot label) "\";")])
                               (for [[k v] attrs]
                                 (str "    " (name k) "=\"" (escape-dot v) "\";"))
                               (for [u sub-nodes]
                                 (str "    " (quote-id u) ";"))
                               ["  }"]))
                     (:subgraphs opts))
         node-lines (for [[u data] nodes
                          :let [lbl   (node-label u data)
                                base  (merge (when (some? lbl) {:label lbl}) (node-attrs u data))
                                final (if (contains? hl-nodes u)
                                        (merge {:color hl-color :style "filled" :fillcolor hl-color} base)
                                        base)]]
                      (str "  " (quote-id u) (format-attrs final) ";"))
         edge-lines (for [[u v data] edges
                          :let [lbl   (edge-label u v data)
                                base  (merge (when (some? lbl) {:label lbl}) (edge-attrs u v data))
                                final (if (edge-highlighted? hl-edges dir? u v)
                                        (merge {:color hl-color :penwidth "2.5"} base)
                                        base)]]
                      (str "  " (quote-id u) conn (quote-id v) (format-attrs final) ";"))]
     (str/join "\n" (concat top-lines sub-lines node-lines edge-lines ["}"])))))
