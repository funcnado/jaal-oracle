(ns jaal-oracle.generators
  "Shared `test.check` generators for JGraphT differential oracle testing."
  (:require [clojure.test.check.generators :as gen]
            [jaal.core :as jaal]))

(defn gen-simple-graph
  "Generates a simple (no self-loops) graph of `kind` (`:directed` or
   `:undirected`) with integer node IDs `0..(n-1)` and edge weights drawn from
   `weight-gen`."
  [kind min-n max-n max-e weight-gen]
  (gen/bind (gen/choose min-n max-n)
            (fn [n]
              (if (<= n 1)
                (gen/return (reduce jaal/add-node (jaal/new-graph kind) (range n)))
                (gen/fmap
                 (fn [edges]
                   (let [g0 (reduce jaal/add-node (jaal/new-graph kind) (range n))]
                     (reduce (fn [g [u v w]]
                               (if (= u v) g (jaal/add-edge g u v w)))
                             g0
                             edges)))
                 (gen/vector (gen/tuple (gen/choose 0 (dec n))
                                        (gen/choose 0 (dec n))
                                        weight-gen)
                             0
                             max-e))))))

(defn gen-connected-undirected
  "Generates a connected simple undirected graph with `n` in `[min-n, max-n]`
   (random spanning tree + extra random edges)."
  [min-n max-n max-extra weight-gen]
  (gen/bind (gen/choose (max 1 min-n) max-n)
            (fn [n]
              (if (= n 1)
                (gen/return (jaal/add-node (jaal/undirected) 0))
                (gen/let [parents (apply gen/tuple (for [v (range 1 n)] (gen/choose 0 (dec v))))
                          t-wts   (gen/vector weight-gen (dec n))
                          extras  (gen/vector (gen/tuple (gen/choose 0 (dec n))
                                                         (gen/choose 0 (dec n))
                                                         weight-gen)
                                              0 max-extra)]
                  (let [g0 (reduce jaal/add-node (jaal/undirected) (range n))
                        g1 (reduce (fn [g i]
                                     (jaal/add-edge g (nth parents i) (inc i) (nth t-wts i)))
                                   g0
                                   (range (dec n)))]
                    (reduce (fn [g [u v w]]
                              (if (or (= u v) (jaal/has-edge? g u v))
                                g
                                (jaal/add-edge g u v w)))
                            g1
                            extras)))))))

(defn gen-tree
  "Generates an undirected tree with `n` in `[min-n, max-n]` rooted at `0`."
  [min-n max-n]
  (gen-connected-undirected min-n max-n 0 (gen/return 1)))

(defn gen-dag
  "Generates a simple directed acyclic graph (`u < v` for every edge) with `n`
   in `[min-n, max-n]`."
  [min-n max-n max-e weight-gen]
  (gen/bind (gen/choose min-n max-n)
            (fn [n]
              (if (<= n 1)
                (gen/return (reduce jaal/add-node (jaal/directed) (range n)))
                (gen/fmap
                 (fn [raw-edges]
                   (let [g0 (reduce jaal/add-node (jaal/directed) (range n))]
                     (reduce (fn [g [u v w]]
                               (cond
                                 (< u v) (jaal/add-edge g u v w)
                                 (> u v) (jaal/add-edge g v u w)
                                 :else   g))
                             g0
                             raw-edges)))
                 (gen/vector (gen/tuple (gen/choose 0 (dec n))
                                        (gen/choose 0 (dec n))
                                        weight-gen)
                             0 max-e))))))

(defn gen-bipartite
  "Generates an undirected bipartite graph with `n-left` nodes `0..n-left-1` and
   `n-right` nodes `n-left..n-left+n-right-1`."
  [min-side max-side max-e weight-gen]
  (gen/let [nl    (gen/choose min-side max-side)
            nr    (gen/choose min-side max-side)
            edges (gen/vector (gen/tuple (gen/choose 0 (dec nl))
                                         (gen/choose nl (+ nl nr -1))
                                         weight-gen)
                              0 max-e)]
    (let [g0 (reduce jaal/add-node (jaal/undirected) (range (+ nl nr)))]
      {:graph (reduce (fn [g [u v w]] (jaal/add-edge g u v w)) g0 edges)
       :left  (set (range nl))
       :right (set (range nl (+ nl nr)))})))

(defn gen-balanced-flow-network
  "Generates a balanced min-cost flow network `{:nodes {u demand} :edges [[u v cap cost] ...]}`."
  [min-n max-n max-e min-cost max-cost dag-only?]
  (gen/let [n     (gen/choose (max 2 min-n) max-n)
            edges (gen/vector (gen/tuple (gen/choose 0 (dec n))
                                         (gen/choose 0 (dec n))
                                         (gen/choose 1 20)
                                         (gen/choose min-cost max-cost))
                              0 max-e)
            pairs (gen/vector (gen/tuple (gen/choose 0 (dec n))
                                         (gen/choose 0 (dec n))
                                         (gen/choose 1 12))
                              0 (quot n 2))]
    (let [dedup-edges
          (vals (reduce (fn [m [u0 v0 cap cost]]
                          (let [[u v] (if (and dag-only? (> u0 v0)) [v0 u0] [u0 v0])]
                            (if (= u v) m (assoc m [u v] [u v cap cost]))))
                        {}
                        edges))
          demands
          (reduce (fn [ds [s0 t0 amt]]
                    (let [[s t] (if (and dag-only? (> s0 t0)) [t0 s0] [s0 t0])]
                      (if (= s t)
                        ds
                        (-> ds (update s - amt) (update t + amt)))))
                  (zipmap (range n) (repeat 0))
                  pairs)]
      {:nodes demands
       :edges (vec dedup-edges)})))
