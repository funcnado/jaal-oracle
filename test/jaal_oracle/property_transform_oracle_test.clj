(ns jaal-oracle.property-transform-oracle-test
  "Differential oracle tests comparing `jaal.property` and `jaal.transform`
   against JGraphT 1.5.3."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [jaal-oracle.bridge :as bridge]
            [jaal-oracle.generators :as g]
            [jaal.core :as jaal]
            [jaal.property :as property]
            [jaal.transform :as tx])
  (:import [org.jgrapht.alg TransitiveClosure TransitiveReduction]
           [org.jgrapht.alg.clique PivotBronKerboschCliqueFinder]
           [org.jgrapht.alg.color BrownBacktrackColoring]
           [org.jgrapht.alg.cycle ChordalityInspector CycleDetector HierholzerEulerianCycle]
           [org.jgrapht.alg.isomorphism VF2GraphIsomorphismInspector]
           [org.jgrapht.alg.partition BipartitePartitioning]
           [org.jgrapht.alg.planar BoyerMyrvoldPlanarityInspector]
           [org.jgrapht.alg.transform LineGraphConverter]
           [org.jgrapht.graph DefaultEdge SimpleGraph]))

(defspec bipartite-matches-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 16 30 (gen/return 1))]
    (let [jg (bridge/jaal->jgrapht gr)]
      (= (property/bipartite? gr)
         (.isBipartite (BipartitePartitioning. jg))))))

(defspec directed-cyclicity-matches-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :directed 1 16 35 (gen/return 1))]
    (let [jg (bridge/jaal->jgrapht gr)]
      (= (property/cyclic? gr)
         (.detectCycles (CycleDetector. jg))))))

(defspec eulerian-circuit-matches-jgrapht 80
  (prop/for-all [gr (g/gen-connected-undirected 2 14 25 (gen/return 1))]
    (let [jg (bridge/jaal->jgrapht gr)]
      (= (property/has-eulerian-circuit? gr)
         (.isEulerian (HierholzerEulerianCycle.) jg)))))

(defspec chordality-matches-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 14 30 (gen/return 1))]
    (let [jg (bridge/jaal->jgrapht gr)]
      (= (property/chordal? gr)
         (.isChordal (ChordalityInspector. jg))))))

(defspec maximal-cliques-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 12 28 (gen/return 1))]
    (let [jg    (bridge/jaal->jgrapht gr)
          j-clq (set (map set (property/all-maximal-cliques gr)))
          jg-clq (set (map set (iterator-seq (.iterator (PivotBronKerboschCliqueFinder. jg)))))]
      (= j-clq jg-clq))))

(defspec exact-coloring-chromatic-number-matches-jgrapht 50
  ;; JGraphT 1.5.3 BrownBacktrackColoring throws ArrayIndexOutOfBoundsException on 1-vertex graphs
  (prop/for-all [gr (g/gen-simple-graph :undirected 2 10 22 (gen/return 1))]
    (let [jg   (bridge/jaal->jgrapht gr)
          j-cn (:chromatic-number (property/coloring-exact gr))
          jg-cn (.getChromaticNumber (BrownBacktrackColoring. jg))]
      (= j-cn jg-cn))))

(defspec planarity-left-right-matches-boyer-myrvold 120
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 16 36 (gen/return 1))]
    (let [jg (bridge/jaal->jgrapht gr)]
      (= (property/planar? gr)
         (.isPlanar (BoyerMyrvoldPlanarityInspector. jg))))))

(defspec vf2-isomorphism-matches-jgrapht 60
  (prop/for-all [[g1 g2] (gen/bind (gen/elements [:directed :undirected])
                                   (fn [k]
                                     (gen/tuple (g/gen-simple-graph k 1 10 20 (gen/return 1))
                                                (g/gen-simple-graph k 1 10 20 (gen/return 1)))))]
    (let [jg1 (bridge/jaal->jgrapht g1)
          jg2 (bridge/jaal->jgrapht g2)]
      (= (tx/isomorphic? g1 g2)
         (.isomorphismExists (VF2GraphIsomorphismInspector. jg1 jg2))))))

(defspec transitive-closure-and-reduction-match-jgrapht 60
  (prop/for-all [gr (g/gen-dag 1 12 25 (gen/return 1))]
    (let [jg-tc (bridge/jaal->jgrapht gr)
          jg-tr (bridge/jaal->jgrapht gr)
          _     (.closeSimpleDirectedGraph TransitiveClosure/INSTANCE jg-tc)
          _     (.reduce TransitiveReduction/INSTANCE jg-tr)
          j-tc  (tx/transitive-closure gr)
          j-tr  (tx/transitive-reduction gr)
          j-tc-edges  (set (for [[u nbrs] (:out-edges j-tc) v (keys nbrs) :when (not= u v)] [u v]))
          jg-tc-edges (set (for [e (.edgeSet jg-tc)] [(.getEdgeSource jg-tc e) (.getEdgeTarget jg-tc e)]))
          j-tr-edges  (set (for [[u nbrs] (:out-edges j-tr) v (keys nbrs)] [u v]))
          jg-tr-edges (set (for [e (.edgeSet jg-tr)] [(.getEdgeSource jg-tr e) (.getEdgeTarget jg-tr e)]))]
      (and (= j-tc-edges jg-tc-edges)
           (= j-tr-edges jg-tr-edges)))))

(defspec line-graph-matches-jgrapht 50
  (prop/for-all [gr (g/gen-simple-graph :undirected 2 10 18 (gen/return 1))]
    (let [jg    (bridge/jaal->jgrapht gr)
          jg-lg (SimpleGraph. DefaultEdge)
          _     (.convertToLineGraph (LineGraphConverter. jg) jg-lg)
          j-lg  (tx/line-graph gr)]
      (and (= (jaal/order j-lg) (.size (.vertexSet jg-lg)))
           (= (jaal/edge-count j-lg) (.size (.edgeSet jg-lg)))))))
