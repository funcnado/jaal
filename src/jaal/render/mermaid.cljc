(ns jaal.render.mermaid
  "Mermaid.js flowchart/graph diagram exporter for `Graph`, `DAG`, and
   `MultiGraph`.

   100% pure `.cljc` string generation — zero dependencies."
  (:require [clojure.string :as str]
            [jaal.dag :as dag]
            [jaal.multi.model :as multi]))

(defn- escape-mermaid
  [s]
  (-> (str s)
      (str/replace "\"" "&quot;")
      (str/replace "\n" "<br/>")))

(defn- wrap-shape
  [shape lbl]
  (let [q (str "\"" (escape-mermaid lbl) "\"")]
    (case shape
      :rect    (str "[" q "]")
      :round   (str "(" q ")")
      :stadium (str "([" q "])")
      :circle  (str "((" q "))")
      :diamond (str "{" q "}")
      :hexagon (str "{{" q "}}")
      (str "[" q "]"))))

(defn- extract-parts
  [g]
  (cond
    (dag/dag? g)
    (extract-parts (dag/to-graph g))

    (multi/multigraph? g)
    {:kind  (multi/kind g)
     :nodes (:nodes g)
     :edges (mapv (fn [{:keys [from to data]}] [from to data])
                  (multi/all-edges g))}

    :else
    (let [dir?  (= :directed (:kind g))
          edges (if dir?
                  (for [[u nbrs] (:out-edges g) [v w] nbrs] [u v w])
                  (loop [entries (seq (:out-edges g)) seen #{} acc []]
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
      {:kind (:kind g) :nodes (:nodes g) :edges (vec edges)})))

(defn- safe-id-map
  "Maps arbitrary Clojure node IDs to valid Mermaid identifiers."
  [nodes]
  (let [raw-str (fn [id] (if (keyword? id) (name id) (str id)))]
    (first
     (reduce (fn [[m used idx] u]
               (let [s (raw-str u)]
                 (if (and (re-matches #"[A-Za-z][A-Za-z0-9_]*" s)
                          (not= s "end")
                          (not (contains? used s)))
                   [(assoc m u s) (conj used s) idx]
                   (let [gen-id (str "n" idx)]
                     [(assoc m u gen-id) (conj used gen-id) (inc idx)]))))
             [{} #{} 0]
             (keys nodes)))))

(defn- edge-highlighted?
  [hl-edges dir? u v]
  (when (seq hl-edges)
    (or (contains? hl-edges [u v])
        (contains? hl-edges (hash-set u v))
        (and (not dir?) (contains? hl-edges [v u])))))

(defn to-mermaid
  "Serializes a `Graph`, `DAG`, or `MultiGraph` to a Mermaid.js diagram string.

   `opts` (optional map):
   - `:direction`       — `:TD` (default), `:TB`, `:LR`, `:RL`, `:BT`
   - `:node-shape`      — `:rect` (default), `:round`, `:stadium`, `:circle`,
                          `:diamond`, `:hexagon`
   - `:node-label`      — `(fn [id data])` returning display label string
   - `:edge-label`      — `(fn [u v data])` returning edge label string (or `nil`)
   - `:highlight-nodes` — set of node IDs to highlight
   - `:highlight-edges` — set of `[u v]` or `#{u v}` pairs to render with thick links
   - `:highlight-style` — Mermaid style string (default `\"fill:#fef08a,stroke:#ef4444,stroke-width:2px\"`)
   - `:subgraphs`       — seq of `{:id str, :label str, :nodes [...]}`"
  ([g] (to-mermaid g {}))
  ([g opts]
   (let [{:keys [kind nodes edges]} (extract-parts g)
         dir?       (= :directed kind)
         direction  (name (get opts :direction :TD))
         shape      (get opts :node-shape :rect)
         id-map     (safe-id-map nodes)
         hl-nodes   (set (:highlight-nodes opts))
         hl-edges   (set (:highlight-edges opts))
         hl-style   (get opts :highlight-style "fill:#fef08a,stroke:#ef4444,stroke-width:2px")
         node-label (get opts :node-label (fn [id data] (if (some? data) (str data) (if (keyword? id) (name id) (str id)))))
         edge-label (get opts :edge-label (fn [_ _ data] (when (some? data) (str data))))
         node-lines (for [[u data] nodes
                          :let [mid (get id-map u)
                                lbl (node-label u data)]]
                      (str "  " mid (wrap-shape shape lbl)))
         sub-lines  (mapcat
                     (fn [{:keys [id label] sub-nodes :nodes}]
                       (concat [(str "  subgraph " (or id "cluster")
                                     (when label (str " [\"" (escape-mermaid label) "\"]")))]
                               (keep (fn [u]
                                       (when-let [mid (get id-map u)]
                                         (str "    " mid)))
                                     sub-nodes)
                               ["  end"]))
                     (:subgraphs opts))
         edge-lines (for [[u v data] edges
                          :let [mu  (get id-map u)
                                mv  (get id-map v)
                                hl? (edge-highlighted? hl-edges dir? u v)
                                lbl (edge-label u v data)
                                op  (cond
                                      (and dir? hl?) "==>"
                                      dir?           "-->"
                                      hl?            "==="
                                      :else          "---")
                                seg (if (some? lbl)
                                      (str op "|\"" (escape-mermaid lbl) "\"|")
                                      op)]]
                      (str "  " mu " " seg " " mv))
         hl-lines   (keep (fn [u]
                            (when-let [mid (get id-map u)]
                              (str "  style " mid " " hl-style)))
                          hl-nodes)]
     (str/join "\n" (concat [(str "graph " direction)] node-lines sub-lines edge-lines hl-lines)))))
