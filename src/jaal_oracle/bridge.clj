(ns jaal-oracle.bridge
  "Conversion helpers between `jaal.model/Graph` and JGraphT `Graph` instances,
   plus numerical comparison utilities for differential oracle testing."
  (:require [jaal.core :as jaal])
  (:import [java.util.function Supplier]
           [org.jgrapht Graph]
           [org.jgrapht.graph DefaultDirectedWeightedGraph SimpleDirectedWeightedGraph
            SimpleWeightedGraph]
           [org.jgrapht.util SupplierUtil]))

(defn- synthetic-vertex-supplier
  "Supplies fresh synthetic negative vertex IDs for JGraphT algorithms (such as
   `JohnsonShortestPaths`) that temporarily augment the graph with a super-source."
  ^Supplier []
  (let [counter (atom -1000000)]
    (reify Supplier
      (get [_] (swap! counter dec)))))

(defn jaal->jgrapht
  "Converts a `jaal.model/Graph` into an equivalent JGraphT weighted `Graph`.

   - Directed graphs produce `SimpleDirectedWeightedGraph` (or
     `DefaultDirectedWeightedGraph` when `:allow-loops?` is true).
   - Undirected graphs produce `SimpleWeightedGraph` (no self-loops)."
  (^Graph [g] (jaal->jgrapht g {}))
  (^Graph [g {:keys [allow-loops?] :or {allow-loops? false}}]
   (let [dir?     (jaal/directed? g)
         v-sup    (synthetic-vertex-supplier)
         e-sup    (SupplierUtil/createDefaultWeightedEdgeSupplier)
         ^Graph jg (cond
                     (and dir? allow-loops?) (DefaultDirectedWeightedGraph. v-sup e-sup)
                     dir?                    (SimpleDirectedWeightedGraph. v-sup e-sup)
                     :else                   (SimpleWeightedGraph. v-sup e-sup))]
     (doseq [u (keys (:nodes g))]
       (.addVertex jg u))
     (if dir?
       (doseq [[u nbrs] (:out-edges g)
               [v w]    nbrs
               :when    (or allow-loops? (not= u v))]
         (let [e (.addEdge jg u v)]
           (when e
             (.setEdgeWeight jg e (double (if (number? w) w 1.0))))))
       (let [seen (java.util.HashSet.)]
         (doseq [[u nbrs] (:out-edges g)
                 [v w]    nbrs
                 :when    (not= u v)]
           (let [pair (if (<= (compare u v) 0) [u v] [v u])]
             (when (.add seen pair)
               (let [e (.addEdge jg u v)]
                 (when e
                   (.setEdgeWeight jg e (double (if (number? w) w 1.0))))))))))
     jg)))

(defn approx=
  "Returns true if `a` and `b` are within `eps`."
  ([a b] (approx= a b 1e-6))
  ([a b eps]
   (<= (abs (- (double a) (double b))) (double eps))))

(defn maps-approx=
  "Returns true if maps `m1` and `m2` have identical keysets and all values are
   within `eps`."
  ([m1 m2] (maps-approx= m1 m2 1e-5))
  ([m1 m2 eps]
   (and (= (set (keys m1)) (set (keys m2)))
        (every? (fn [k] (approx= (get m1 k) (get m2 k) eps))
                (keys m1)))))
