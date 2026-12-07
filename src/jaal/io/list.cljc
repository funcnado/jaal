(ns jaal.io.list
  "Edge-list and adjacency-list data & text serialization/parsing for `Graph`."
  (:require [clojure.string :as str]
            [jaal.model :as model]))

;; =============================================================================
;; Data-Level Conversions
;; =============================================================================

(defn to-edge-list
  "Extracts edges of `g` as a vector of `[u v w]` triples (each undirected edge
   emitted once)."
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

(defn from-edge-list
  "Builds a `Graph` of `kind` (`:directed` or `:undirected`) from `[u v]` or
   `[u v w]` edge tuples."
  [kind edges]
  (model/from-edges kind edges))

(defn to-adjacency-list
  "Converts `g` into an adjacency list map `{u [[v w] ...]}` (including
   isolated nodes as `{u []}`)."
  [g]
  (reduce-kv (fn [m u _]
               (assoc m u (mapv (fn [[v w]] [v w]) (get-in g [:out-edges u] {}))))
             {}
             (:nodes g)))

(defn from-adjacency-list
  "Builds a `Graph` of `kind` from `{u [[v w] ...]}` or `{u [v ...]}`."
  [kind adj-map]
  (let [g0 (reduce (fn [g u] (model/add-node g u)) (model/new-graph kind) (keys adj-map))]
    (reduce-kv (fn [g u nbrs]
                 (reduce (fn [acc entry]
                           (if (sequential? entry)
                             (let [[v w] entry]
                               (model/add-edge acc u v (if (= 2 (count entry)) w 1)))
                             (model/add-edge acc u entry 1)))
                         g
                         nbrs))
               g0
               adj-map)))

;; =============================================================================
;; Text Serialization & Parsing (Pure .cljc)
;; =============================================================================

(defn- parse-number-or-str
  [token]
  (cond
    (re-matches #"-?\d+" token)
    #?(:clj  (Long/parseLong token)
       :cljs (js/parseInt token 10))

    (re-matches #"-?\d+\.\d+" token)
    #?(:clj  (Double/parseDouble token)
       :cljs (js/parseFloat token))

    :else
    token))

(defn serialize-edge-list
  "Serializes `g` to a newline-separated edge list string (`u v` or `u v w`).
   `opts`: `:delimiter` (default `\" \"`), `:weighted?` (default `true`)."
  ([g] (serialize-edge-list g {}))
  ([g opts]
   (let [delim     (get opts :delimiter " ")
         weighted? (get opts :weighted? true)]
     (str/join "\n"
               (for [[u v w] (to-edge-list g)]
                 (if (and weighted? (some? w))
                   (str u delim v delim w)
                   (str u delim v)))))))

(defn parse-edge-list
  "Parses a whitespace/delimiter-separated edge list string into a `Graph` of
   `kind`. Ignores blank lines and `#` comment lines.

   `opts`:
   - `:delimiter` — regex or string separator (default `#\"\\s+\"`)
   - `:node-fn`   — parses node ID token (default parses integers/floats or keeps string)
   - `:weight-fn` — parses weight token (default parses integers/floats or keeps string)"
  ([kind s] (parse-edge-list kind s {}))
  ([kind s opts]
   (let [delim     (get opts :delimiter #"\s+")
         split-re  (if (string? delim) (re-pattern delim) delim)
         node-fn   (get opts :node-fn parse-number-or-str)
         weight-fn (get opts :weight-fn parse-number-or-str)
         lines     (->> (str/split-lines s)
                        (map str/trim)
                        (remove #(or (str/blank? %) (str/starts-with? % "#"))))]
     (reduce (fn [g line]
               (let [parts (str/split line split-re)]
                 (if (< (count parts) 2)
                   g
                   (let [u (node-fn (nth parts 0))
                         v (node-fn (nth parts 1))
                         w (if (>= (count parts) 3) (weight-fn (nth parts 2)) 1)]
                     (model/add-edge g u v w)))))
             (model/new-graph kind)
             lines))))

(defn serialize-adjacency-list
  "Serializes `g` to adjacency-list text lines (`u: v1 v2 ...` or `u: v1,w1 ...`).
   `opts`: `:weighted?` (default `false`)."
  ([g] (serialize-adjacency-list g {}))
  ([g opts]
   (let [weighted? (get opts :weighted? false)]
     (str/join "\n"
               (for [[u nbrs] (to-adjacency-list g)]
                 (let [items (map (fn [[v w]]
                                    (if (and weighted? (some? w)) (str v "," w) (str v)))
                                  nbrs)]
                   (if (seq items)
                     (str u " " (str/join " " items))
                     (str u))))))))

(defn parse-adjacency-list
  "Parses whitespace-separated adjacency-list lines (`u v1 v2 ...` or `u v1,w1 ...`)
   into a `Graph` of `kind`. Ignores blank lines and `#` comments."
  ([kind s] (parse-adjacency-list kind s {}))
  ([kind s opts]
   (let [node-fn   (get opts :node-fn parse-number-or-str)
         weight-fn (get opts :weight-fn parse-number-or-str)
         lines     (->> (str/split-lines s)
                        (map str/trim)
                        (remove #(or (str/blank? %) (str/starts-with? % "#"))))]
     (reduce (fn [g line]
               (let [[head & tail] (str/split line #"\s+")
                     u             (node-fn head)
                     g1            (if (model/has-node? g u) g (model/add-node g u))]
                 (reduce (fn [acc tok]
                           (let [[vt wt] (str/split tok #"," 2)
                                 v       (node-fn vt)
                                 w       (if wt (weight-fn wt) 1)]
                             (model/add-edge acc u v w)))
                         g1
                         tail)))
             (model/new-graph kind)
             lines))))
