(ns jaal-oracle.property-transform-oracle-test
  "Differential oracle tests comparing `jaal.property` and `jaal.transform`
   against JGraphT 1.5.3."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [jaal-oracle.bridge :as bridge]
            [jaal-oracle.generators :as g]
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.property :as property]
            [jaal.transform :as tx])
  (:import [org.jgrapht GraphMetrics]
           [org.jgrapht.alg TransitiveClosure TransitiveReduction]
           [org.jgrapht.alg.clique ChordalGraphMaxCliqueFinder PivotBronKerboschCliqueFinder]
           [org.jgrapht.alg.color BrownBacktrackColoring ChordalGraphColoring
            SaturationDegreeColoring SmallestDegreeLastColoring]
           [org.jgrapht.alg.cycle ChordalityInspector CycleDetector
            HierholzerEulerianCycle JohnsonSimpleCycles PatonCycleBase]
           [org.jgrapht.alg.independentset ChordalGraphIndependentSetFinder]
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

(defn- canonical-cycle
  [c]
  (let [n   (count c)
        idx (loop [i 1 best 0]
              (if (< i n)
                (if (neg? (compare (nth c i) (nth c best)))
                  (recur (inc i) i)
                  (recur (inc i) best))
                best))]
    (into (subvec c idx) (subvec c 0 idx))))

(defspec simple-cycles-match-jgrapht-johnson 60
  (prop/for-all [gr (g/gen-simple-graph :directed 1 8 18 (gen/return 1))]
    (let [jg     (bridge/jaal->jgrapht gr)
          j-cs   (property/simple-cycles gr)
          jg-cs  (.findSimpleCycles (JohnsonSimpleCycles. jg))
          j-set  (set (map canonical-cycle j-cs))
          jg-set (set (map #(canonical-cycle (vec %)) jg-cs))]
      (and (= (count j-cs) (count j-set))
           (= j-set jg-set)))))

(defspec cycle-basis-and-girth-match-jgrapht 80
  (prop/for-all [[kind gr] (gen/bind (gen/elements [:undirected :directed])
                                     (fn [k]
                                       (gen/tuple (gen/return k)
                                                  (g/gen-simple-graph k 1 14 28 (gen/return 1)))))]
    (let [jg      (bridge/jaal->jgrapht gr)
          j-girth (property/girth gr)
          jg-g    (GraphMetrics/getGirth jg)
          girth-ok? (if (= jg-g Integer/MAX_VALUE)
                      (nil? j-girth)
                      (= j-girth jg-g))]
      (and girth-ok?
           (if (= kind :undirected)
             (let [j-basis  (property/cycle-basis gr)
                   jg-basis (.getCycles (.getCycleBasis (PatonCycleBase. jg)))]
               (and (= (count j-basis) (count jg-basis))
                    (every? (fn [cyc]
                              (let [k (count cyc)]
                                (and (>= k 3)
                                     (= k (count (set cyc)))
                                     (every? #(jaal/has-edge? gr (nth cyc %) (nth cyc (mod (inc %) k)))
                                             (range k)))))
                            j-basis)))
             true)))))

(defspec eulerian-circuit-matches-jgrapht 80
  (prop/for-all [gr (g/gen-connected-undirected 2 14 25 (gen/return 1))]
    (let [jg     (bridge/jaal->jgrapht gr)
          jg-alg (HierholzerEulerianCycle.)
          j-has? (property/has-eulerian-circuit? gr)
          jg-has? (.isEulerian jg-alg jg)]
      (and (= j-has? jg-has?)
           (if j-has?
             (let [walk  (property/eulerian-circuit gr)
                   jg-ec (.getEulerianCycle jg-alg jg)]
               (and (some? walk)
                    (= (first walk) (peek walk))
                    (= (dec (count walk)) (.getLength jg-ec))))
             (nil? (property/eulerian-circuit gr)))))))

(defspec chordality-matches-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 14 30 (gen/return 1))]
    (let [jg      (bridge/jaal->jgrapht gr)
          j-ch?   (property/chordal? gr)
          jg-ch?  (.isChordal (ChordalityInspector. jg))]
      (and (= j-ch? jg-ch?)
           (if j-ch?
             (let [j-col  (property/chordal-coloring gr)
                   jg-col (.getColoring (ChordalGraphColoring. jg))
                   j-clq  (property/chordal-max-clique gr)
                   jg-clq (.getClique (ChordalGraphMaxCliqueFinder. jg))
                   j-mis  (property/chordal-max-independent-set gr)
                   jg-mis (.getIndependentSet (ChordalGraphIndependentSetFinder. jg))]
               (and (property/valid-coloring? gr (:colors j-col))
                    (= (:chromatic-number j-col) (.getNumberColors jg-col))
                    (= (count j-clq) (count jg-clq))
                    (= (count j-mis) (count jg-mis))))
             (and (nil? (property/chordal-coloring gr))
                  (nil? (property/chordal-max-clique gr))
                  (nil? (property/chordal-max-independent-set gr))))))))

(defspec maximal-cliques-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 12 28 (gen/return 1))]
    (let [jg     (bridge/jaal->jgrapht gr)
          j-clq  (set (map set (property/all-maximal-cliques gr)))
          jg-clq (set (map set (iterator-seq (.iterator (PivotBronKerboschCliqueFinder. jg)))))
          j-max  (property/max-clique gr)
          jg-max (if (seq jg-clq) (apply max (map count jg-clq)) 0)]
      (and (= j-clq jg-clq)
           (= (count j-max) jg-max)
           (contains? jg-clq j-max)))))

(defspec exact-coloring-chromatic-number-matches-jgrapht 50
  ;; JGraphT 1.5.3 BrownBacktrackColoring throws ArrayIndexOutOfBoundsException on 1-vertex graphs
  (prop/for-all [gr (g/gen-simple-graph :undirected 2 10 22 (gen/return 1))]
    (let [jg      (bridge/jaal->jgrapht gr)
          j-exact (property/coloring-exact gr)
          j-dsat  (property/coloring-dsatur gr)
          j-sdl   (property/coloring-sdl gr)
          j-grd   (property/coloring-greedy gr)
          jg-cn   (.getChromaticNumber (BrownBacktrackColoring. jg))
          jg-dsat (.getNumberColors (.getColoring (SaturationDegreeColoring. jg)))
          jg-sdl  (.getNumberColors (.getColoring (SmallestDegreeLastColoring. jg)))]
      (and (= (:chromatic-number j-exact) jg-cn)
           (property/valid-coloring? gr (:colors j-exact))
           (property/valid-coloring? gr (:colors j-dsat))
           (property/valid-coloring? gr (:colors j-sdl))
           (property/valid-coloring? gr (:colors j-grd))
           (>= (:chromatic-number j-dsat) jg-cn)
           (>= (:chromatic-number j-sdl) jg-cn)
           (>= (:chromatic-number j-grd) jg-cn)
           (>= jg-dsat jg-cn)
           (>= jg-sdl jg-cn)))))

(defspec planarity-left-right-matches-boyer-myrvold 120
  (prop/for-all [gr (g/gen-simple-graph :undirected 1 16 36 (gen/return 1))]
    (let [jg  (bridge/jaal->jgrapht gr)
          jp  (property/planar? gr)
          jgp (.isPlanar (BoyerMyrvoldPlanarityInspector. jg))]
      (and (= jp jgp)
           (if jp
             (let [emb     (property/planar-embedding gr)
                   faces   (property/embedding-faces emb)
                   comps   (conn/connected-components gr)
                   nontriv (count (filter #(> (count %) 1) comps))
                   nv      (reduce + 0 (map #(if (> (count %) 1) (count %) 0) comps))
                   ne      (jaal/edge-count gr)
                   nf      (count faces)]
               (and (some? emb)
                    (= (set (keys emb)) (set (keys (:nodes gr))))
                    (= (+ (- nv ne) nf) (* 2 nontriv))))
             (nil? (property/planar-embedding gr)))))))

(defspec vf2-isomorphism-matches-jgrapht 60
  (prop/for-all [[g1 g2] (gen/bind (gen/elements [:directed :undirected])
                                   (fn [k]
                                     (gen/tuple (g/gen-simple-graph k 1 10 20 (gen/return 1))
                                                (g/gen-simple-graph k 1 10 20 (gen/return 1)))))]
    (let [jg1 (bridge/jaal->jgrapht g1)
          jg2 (bridge/jaal->jgrapht g2)]
      (= (tx/isomorphic? g1 g2)
         (.isomorphismExists (VF2GraphIsomorphismInspector. jg1 jg2))))))

(defspec vf2-permuted-isomorphism-matches-jgrapht 60
  (prop/for-all [[g1 perm]
                 (gen/bind (gen/elements [:directed :undirected])
                           (fn [k]
                             (gen/bind (g/gen-simple-graph k 2 10 22 (gen/return 1))
                                       (fn [g]
                                         (gen/tuple (gen/return g)
                                                    (gen/shuffle (vec (range (jaal/order g)))))))))]
    (let [g2  (tx/relabel-nodes g1 (zipmap (range (jaal/order g1)) perm))
          jg1 (bridge/jaal->jgrapht g1)
          jg2 (bridge/jaal->jgrapht g2)]
      (and (true? (tx/isomorphic? g1 g2))
           (.isomorphismExists (VF2GraphIsomorphismInspector. jg1 jg2))))))

(defspec transitive-closure-cyclic-matches-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :directed 1 12 28 (gen/return 1))]
    (let [jg     (bridge/jaal->jgrapht gr)
          _      (.closeSimpleDirectedGraph TransitiveClosure/INSTANCE jg)
          j-tc   (tx/transitive-closure gr)
          j-es   (set (for [[u nbrs] (:out-edges j-tc) v (keys nbrs) :when (not= u v)] [u v]))
          jg-es  (set (for [e (.edgeSet jg)] [(.getEdgeSource jg e) (.getEdgeTarget jg e)]))]
      (= j-es jg-es))))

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
