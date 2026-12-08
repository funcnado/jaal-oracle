(ns jaal-oracle.analytics-oracle-test
  "Differential oracle tests comparing `jaal.centrality`, `jaal.health`, and
   `jaal.community` metrics against JGraphT 1.5.3."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [jaal-oracle.bridge :as bridge]
            [jaal-oracle.generators :as g]
            [jaal.centrality :as cent]
            [jaal.community :as comm]
            [jaal.core :as jaal]
            [jaal.health :as health])
  (:import [org.jgrapht GraphMetrics]
           [org.jgrapht.alg.clustering UndirectedModularityMeasurer]
           [org.jgrapht.alg.scoring BetweennessCentrality ClosenessCentrality
            ClusteringCoefficient EdgeBetweennessCentrality EigenvectorCentrality
            HarmonicCentrality KatzCentrality PageRank]
           [org.jgrapht.alg.shortestpath GraphMeasurer]))

(defspec pagerank-matches-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :directed 2 16 35 (gen/return 1))]
    (let [jg    (bridge/jaal->jgrapht gr)
          j-pr  (cent/pagerank gr {:damping 0.85 :max-iterations 200 :tolerance 1e-10})
          jg-pr (into {} (.getScores (PageRank. jg 0.85 200 1e-10)))]
      (bridge/maps-approx= j-pr jg-pr 1e-4))))

(defspec eigenvector-centrality-matches-jgrapht 60
  ;; Connected non-bipartite graphs have a unique Perron-Frobenius principal eigenvector
  (prop/for-all [gr (g/gen-connected-undirected 3 14 25 (gen/return 1))]
    (let [;; Add a triangle on {0,1,2} to guarantee aperiodicity & unique convergence
          gr+   (-> gr
                    (jaal/add-edge 0 1 1)
                    (jaal/add-edge 1 2 1)
                    (jaal/add-edge 0 2 1))
          jg    (bridge/jaal->jgrapht gr+)
          j-ev  (cent/eigenvector gr+ {:max-iterations 400 :tolerance 1e-10})
          jg-ev (into {} (.getScores (EigenvectorCentrality. jg 400 1e-10)))]
      (bridge/maps-approx= j-ev jg-ev 1e-4))))

(defspec katz-centrality-matches-jgrapht 60
  (prop/for-all [gr (gen/bind (gen/elements [:directed :undirected])
                              #(g/gen-simple-graph % 2 14 28 (gen/return 1)))]
    (let [jg    (bridge/jaal->jgrapht gr)
          ;; alpha = 0.04 < 1 / max_degree ensures strict spectral convergence
          j-kz  (cent/katz gr {:alpha 0.04 :beta 1.0 :max-iterations 300 :tolerance 1e-10 :normalized? false})
          jg-kz (into {} (.getScores (KatzCentrality. jg 0.04 300 1e-10)))]
      (bridge/maps-approx= j-kz jg-kz 1e-4))))

(defspec closeness-and-harmonic-match-jgrapht 60
  (prop/for-all [gr (g/gen-connected-undirected 2 14 25 (gen/choose 1 15))]
    (let [jg    (bridge/jaal->jgrapht gr)
          j-cl  (cent/closeness gr)
          jg-cl (into {} (.getScores (ClosenessCentrality. jg)))
          j-hm  (cent/harmonic gr)
          jg-hm (into {} (.getScores (HarmonicCentrality. jg true true)))]
      (and (bridge/maps-approx= j-cl jg-cl 1e-5)
           (bridge/maps-approx= j-hm jg-hm 1e-5)))))

(defspec betweenness-and-edge-betweenness-match-jgrapht 60
  (prop/for-all [[kind gr] (gen/bind (gen/elements [:directed :undirected])
                                     (fn [k]
                                       (gen/tuple (gen/return k)
                                                  (g/gen-simple-graph k 2 14 28 (gen/choose 1 20)))))]
    (let [jg     (bridge/jaal->jgrapht gr)
          j-bw   (cent/betweenness gr {:normalized? false})
          jg-bw  (into {} (.getScores (BetweennessCentrality. jg false)))
          j-ebw  (cent/edge-betweenness gr {:normalized? false})
          jg-es  (.getScores (EdgeBetweennessCentrality. jg))
          jg-ebw (into {}
                       (for [[e score] jg-es
                             :let [u (.getEdgeSource jg e)
                                   v (.getEdgeTarget jg e)
                                   k (if (= kind :directed) [u v] #{u v})]]
                         [k score]))]
      (and (bridge/maps-approx= j-bw jg-bw 1e-5)
           (bridge/maps-approx= j-ebw jg-ebw 1e-5)))))

(defspec diameter-radius-eccentricity-match-jgrapht 60
  (prop/for-all [gr (g/gen-connected-undirected 2 14 22 (gen/choose 1 20))]
    (let [jg    (bridge/jaal->jgrapht gr)
          gm    (GraphMeasurer. jg)
          j-d   (health/diameter gr)
          j-r   (health/radius gr)
          jg-e  (into {} (.getVertexEccentricityMap gm))]
      (and (bridge/approx= j-d (.getDiameter gm))
           (bridge/approx= j-r (.getRadius gm))
           (every? (fn [[u ecc]]
                     (bridge/approx= (health/eccentricity gr u) ecc))
                   jg-e)))))

(defspec clustering-triangles-and-modularity-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :undirected 2 15 35 (gen/return 1))]
    (let [jg     (bridge/jaal->jgrapht gr)
          jg-cc  (ClusteringCoefficient. jg)
          j-lcc  (into {} (for [u (keys (:nodes gr))] [u (comm/clustering-coefficient gr u)]))
          jg-lcc (into {} (.getScores jg-cc))
          jg-tr  (.getGlobalClusteringCoefficient jg-cc)
          j-tr   (comm/transitivity gr)
          j-tri  (comm/count-triangles gr)
          jg-tri (GraphMetrics/getNumberOfTriangles jg)
          part   (comm/leiden gr {:seed 42})
          j-mod  (comm/modularity gr part)
          jg-mod (.modularity (UndirectedModularityMeasurer. jg)
                              (vec (vals (:communities part))))]
      (and (bridge/maps-approx= j-lcc jg-lcc 1e-6)
           (= j-tri jg-tri)
           (= (* 3 j-tri) (reduce + 0 (vals (comm/triangles-per-node gr))))
           (bridge/approx= (comm/average-clustering-coefficient gr)
                           (.getAverageClusteringCoefficient jg-cc) 1e-6)
           ;; JGraphT returns NaN when there are 0 connected triplets; jaal returns 0.0
           (if (Double/isNaN jg-tr)
             (bridge/approx= j-tr 0.0 1e-6)
             (bridge/approx= j-tr jg-tr 1e-6))
           (if (pos? (count (.edgeSet jg)))
             (bridge/approx= j-mod jg-mod 1e-5)
             true)))))
