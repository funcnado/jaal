(ns jaal.pathfinding.brandes
  "Ulrik Brandes' algorithm building blocks for shortest-path counting and
   node/edge betweenness dependency accumulation.

   Reference: Brandes, U. (2001). A faster algorithm for betweenness centrality."
  (:require [jaal.internal.pairing-heap :as pq]
            [jaal.model :as model]))

(defn discovery
  "Runs the weighted Brandes discovery phase from `source` in `g`.

   `opts` (optional map): `:zero` (0), `:add` (+), `:compare` (`compare`).
   Returns `{:stack [...] :predecessors {v [u ...]} :sigmas {v count} :distances {v d}}`
   where `:stack` is ordered from farthest to closest node (ready for back-propagation)."
  ([g source]
   (discovery g source {}))
  ([g source opts]
   (if-not (model/has-node? g source)
     {:stack [] :predecessors {} :sigmas {} :distances {}}
     (let [zero   (get opts :zero 0)
           add    (get opts :add +)
           cmp    (get opts :compare compare)
           out    (:out-edges g)
           pq-cmp (fn [[d1 _] [d2 _]] (<= (cmp d1 d2) 0))]
       (loop [frontier (pq/push (pq/heap pq-cmp) [zero source])
              dists    {source zero}
              sigmas   {source 1}
              preds    {}
              stack    ()
              settled  #{}]
         (if-let [[[dv v] rest-pq] (pq/pop frontier)]
           (if (contains? settled v)
             (recur rest-pq dists sigmas preds stack settled)
             (let [settled' (conj settled v)
                   sigma-v  (get sigmas v 0)
                   [pq' ds' ss' ps']
                   (reduce-kv
                    (fn [[q-acc ds ss ps] w weight]
                      (if (contains? settled' w)
                        [q-acc ds ss ps]
                        (let [w-val (if (nil? weight) 1 weight)
                              cand  (add dv w-val)
                              old   (get ds w ::inf)]
                          (cond
                            (or (= ::inf old) (neg? (cmp cand old)))
                            [(pq/push q-acc [cand w])
                             (assoc ds w cand)
                             (assoc ss w sigma-v)
                             (assoc ps w [v])]

                            (zero? (cmp cand old))
                            [q-acc
                             ds
                             (update ss w + sigma-v)
                             (update ps w conj v)]

                            :else
                            [q-acc ds ss ps]))))
                    [rest-pq dists sigmas preds]
                    (get out v {}))]
               (recur pq' ds' ss' ps' (conj stack v) settled')))
           {:stack        (vec stack)
            :predecessors preds
            :sigmas       sigmas
            :distances    dists}))))))

(defn accumulate-node-dependencies
  "Back-propagates node dependency scores `δ(s|v)` from a Brandes discovery
   result `{:stack :predecessors :sigmas}`.
   Returns `{node-id dependency-float}`."
  [{:keys [stack predecessors sigmas]}]
  (reduce (fn [deltas v]
            (let [sigma-v (double (get sigmas v 0))
                  delta-v (get deltas v 0.0)]
              (if (zero? sigma-v)
                deltas
                (reduce (fn [acc u]
                          (let [sigma-u (double (get sigmas u 0))
                                contrib (* (/ sigma-u sigma-v) (+ 1.0 delta-v))]
                            (update acc u (fnil + 0.0) contrib)))
                        deltas
                        (get predecessors v)))))
          {}
          stack))

(defn accumulate-edge-dependencies
  "Back-propagates edge dependency scores from a Brandes discovery result.
   Returns `{edge-key dependency-float}` where `edge-key` is `[u v]` when
   `directed?` is true, or `(hash-set u v)` when `directed?` is false."
  ([discovery-result]
   (accumulate-edge-dependencies discovery-result false))
  ([{:keys [stack predecessors sigmas]} directed?]
   (second
    (reduce (fn [[nd ed] v]
              (let [sigma-v (double (get sigmas v 0))
                    delta-v (get nd v 0.0)]
                (if (zero? sigma-v)
                  [nd ed]
                  (reduce (fn [[nd-acc ed-acc] u]
                            (let [sigma-u (double (get sigmas u 0))
                                  c       (* (/ sigma-u sigma-v) (+ 1.0 delta-v))
                                  ekey    (if directed? [u v] (hash-set u v))]
                              [(update nd-acc u (fnil + 0.0) c)
                               (update ed-acc ekey (fnil + 0.0) c)]))
                          [nd ed]
                          (get predecessors v)))))
            [{} {}]
            stack))))
