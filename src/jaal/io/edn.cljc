(ns jaal.io.edn
  "Lossless native Clojure EDN serialization and deserialization for `Graph`,
   `DAG`, and `MultiGraph`.

   100% pure `.cljc` using `clojure.edn/read-string` (JVM/Babashka) or
   `cljs.reader/read-string` (ClojureScript) and `pr-str`."
  (:require #?(:clj  [clojure.edn :as edn]
               :cljs [cljs.reader :as reader])
            [jaal.dag :as dag]
            [jaal.model :as model]
            [jaal.multi.model :as multi]))

(defn- simple-edges
  [g]
  (if (model/directed? g)
    (vec (for [[u nbrs] (:out-edges g) [v w] nbrs] [u v w]))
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
        acc))))

(defn to-data
  "Converts a `Graph`, `DAG`, or `MultiGraph` into a plain EDN-friendly map."
  [g]
  (cond
    (dag/dag? g)
    (let [inner (dag/to-graph g)]
      {:type  :dag
       :kind  :directed
       :nodes (:nodes inner)
       :edges (simple-edges inner)})

    (multi/multigraph? g)
    {:type  :multigraph
     :kind  (multi/kind g)
     :nodes (:nodes g)
     :edges (mapv (fn [{:keys [from to data]}] [from to data])
                  (multi/all-edges g))}

    :else
    {:type  :graph
     :kind  (:kind g)
     :nodes (:nodes g)
     :edges (simple-edges g)}))

(defn from-data
  "Reconstructs a `Graph`, `DAG`, or `MultiGraph` from a map produced by
   `to-data`."
  [{:keys [type kind nodes edges]}]
  (case (or type :graph)
    :graph
    (let [g0 (reduce-kv model/add-node (model/new-graph (or kind :directed)) nodes)]
      (model/add-edges g0 edges))

    :dag
    (let [g0 (reduce-kv model/add-node (model/directed) nodes)]
      (dag/from-graph! (model/add-edges g0 edges)))

    :multigraph
    (let [mg0 (reduce-kv multi/add-node (multi/new-graph (or kind :directed)) nodes)]
      (multi/add-edges mg0 edges))

    (throw (ex-info (str "Unknown EDN graph :type: " (pr-str type)) {:type type}))))

(defn serialize
  "Serializes a `Graph`, `DAG`, or `MultiGraph` to an EDN string."
  [g]
  (pr-str (to-data g)))

#?(:clj
   (defn- read-edn [opts s] (edn/read-string opts s))
   :cljs
   (defn- read-edn [_opts s] (reader/read-string s)))

(defn parse
  "Parses an EDN string produced by `serialize` back into a `Graph`, `DAG`, or
   `MultiGraph`. Accepts optional `edn-opts` (passed to `clojure.edn/read-string`
   on JVM/Babashka)."
  ([s] (parse s {}))
  ([s edn-opts]
   (from-data (read-edn edn-opts s))))
