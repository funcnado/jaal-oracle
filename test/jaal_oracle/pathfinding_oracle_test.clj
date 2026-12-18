(ns jaal-oracle.pathfinding-oracle-test
  "Differential oracle tests comparing `jaal.pathfinding` against JGraphT 1.5.3."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [jaal-oracle.bridge :as bridge]
            [jaal-oracle.generators :as g]
            [jaal.core :as jaal]
            [jaal.pathfinding :as pf])
  (:import [org.jgrapht.alg.cycle ChinesePostman]
           [org.jgrapht.alg.interfaces AStarAdmissibleHeuristic]
           [org.jgrapht.alg.lca EulerTourRMQLCAFinder HeavyPathLCAFinder]
           [org.jgrapht.alg.shortestpath AStarShortestPath AllDirectedPaths BFSShortestPath
            BellmanFordShortestPath BidirectionalDijkstraShortestPath
            DijkstraShortestPath FloydWarshallShortestPaths JohnsonShortestPaths
            NegativeCycleDetectedException SuurballeKDisjointShortestPaths YenKShortestPath]))

(defspec dijkstra-and-bidirectional-match-jgrapht 80
  (prop/for-all [gr (gen/bind (gen/elements [:directed :undirected])
                              #(g/gen-simple-graph % 2 15 35 (gen/choose 0 50)))]
    (let [jg      (bridge/jaal->jgrapht gr)
          src     0
          dst     (dec (jaal/order gr))
          j-dijk  (pf/dijkstra gr src dst)
          j-bidir (pf/bidirectional-dijkstra gr src dst)
          j-sssp  (pf/single-source-distances gr src)
          jg-dijk (.getPath (DijkstraShortestPath. jg) src dst)
          jg-bi   (.getPath (BidirectionalDijkstraShortestPath. jg) src dst)
          jg-sp   (.getPaths (DijkstraShortestPath. jg) src)]
      (and
       ;; Point-to-point reachability & exact weight
       (if (nil? jg-dijk)
         (and (nil? j-dijk) (nil? j-bidir) (nil? jg-bi))
         (and (some? j-dijk)
              (some? j-bidir)
              (bridge/approx= (:weight j-dijk) (.getWeight jg-dijk))
              (bridge/approx= (:weight j-bidir) (.getWeight jg-bi))))
       ;; Single-source distances match across every vertex
       (every? (fn [v]
                 (let [dw (.getWeight jg-sp v)]
                   (if (Double/isFinite dw)
                     (and (contains? j-sssp v)
                          (bridge/approx= (get j-sssp v) dw))
                     (not (contains? j-sssp v)))))
               (keys (:nodes gr)))))))

(defn- valid-negative-cycle?
  [gr {:keys [nodes weight]}]
  (and (vector? nodes)
       (>= (count nodes) 2)
       (= (first nodes) (peek nodes))
       (= (count (butlast nodes)) (count (set (butlast nodes))))
       (every? (fn [[u v]] (jaal/has-edge? gr u v))
               (partition 2 1 nodes))
       (let [w-sum (reduce + 0 (map (fn [[u v]] (get-in gr [:out-edges u v]))
                                    (partition 2 1 nodes)))]
         (and (bridge/approx= w-sum weight) (neg? weight)))))

(defspec bellman-ford-and-negative-cycles-match-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :directed 2 12 28 (gen/choose -8 20))]
    (let [jg     (bridge/jaal->jgrapht gr)
          src    0
          dst    (dec (jaal/order gr))
          j-bf   (pf/bellman-ford gr src dst)
          j-neg? (pf/negative-cycle? gr src)
          j-nc   (pf/negative-cycle gr src)
          jg-res (try
                   [:ok (.getPath (BellmanFordShortestPath. jg) src dst)]
                   (catch NegativeCycleDetectedException _
                     [:neg-cycle nil]))]
      (if (= :neg-cycle (first jg-res))
        (and (true? j-neg?)
             (= :negative-cycle j-bf)
             (some? j-nc)
             (valid-negative-cycle? gr j-nc))
        (let [jg-path (second jg-res)]
          (and (false? j-neg?)
               (nil? j-nc)
               (if (nil? jg-path)
                 (nil? j-bf)
                 (and (map? j-bf)
                      (bridge/approx= (:weight j-bf) (.getWeight jg-path))))))))))

(defspec floyd-warshall-and-johnson-match-jgrapht 60
  (prop/for-all [gr (g/gen-dag 2 10 25 (gen/choose -10 20))]
    (let [jg   (bridge/jaal->jgrapht gr)
          j-fw (pf/floyd-warshall gr)
          j-jn (pf/johnson gr)
          jg-fw (FloydWarshallShortestPaths. jg)
          jg-jn (JohnsonShortestPaths. jg)
          ns    (keys (:nodes gr))]
      (and (map? j-fw)
           (map? j-jn)
           (every? (fn [u]
                     (every? (fn [v]
                               (let [w-fw (.getPathWeight jg-fw u v)
                                     w-jn (.getPathWeight jg-jn u v)]
                                 (if (Double/isFinite w-fw)
                                   (and (bridge/approx= (get j-fw [u v]) w-fw)
                                        (bridge/approx= (get j-jn [u v]) w-jn))
                                   (and (not (contains? j-fw [u v]))
                                        (not (contains? j-jn [u v]))))))
                             ns))
                   ns)))))

(defspec floyd-warshall-and-johnson-negative-cycles-match-jgrapht 80
  (prop/for-all [gr (g/gen-simple-graph :directed 2 10 22 (gen/choose -6 15))]
    (let [jg      (bridge/jaal->jgrapht gr)
          j-fw    (pf/floyd-warshall gr)
          j-jn    (pf/johnson gr)
          j-nc    (pf/negative-cycle gr)
          jg-neg? (try
                    (.getPathWeight (JohnsonShortestPaths. jg) 0 0)
                    false
                    (catch NegativeCycleDetectedException _ true))]
      (if jg-neg?
        (and (= :negative-cycle j-fw)
             (= :negative-cycle j-jn)
             (some? j-nc)
             (valid-negative-cycle? gr j-nc))
        (and (map? j-fw) (map? j-jn) (nil? j-nc))))))

(defspec yen-k-shortest-paths-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :directed 3 10 25 (gen/choose 1 20))
                 k  (gen/choose 1 5)]
    (let [jg     (bridge/jaal->jgrapht gr)
          src    0
          dst    (dec (jaal/order gr))
          j-res  (pf/k-shortest-paths gr src dst k)
          jg-res (.getPaths (YenKShortestPath. jg) src dst k)]
      (and (= (count j-res) (.size jg-res))
           (every? true?
                   (map (fn [jp jgp]
                          (bridge/approx= (:weight jp) (.getWeight jgp)))
                        j-res jg-res))))))

(defspec suurballe-edge-disjoint-paths-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :directed 3 12 30 (gen/choose 1 25))]
    (let [jg     (bridge/jaal->jgrapht gr)
          src    0
          dst    (dec (jaal/order gr))
          j-res  (pf/suurballe gr src dst)
          jg-res (.getPaths (SuurballeKDisjointShortestPaths. jg) src dst 2)]
      (if (< (.size jg-res) 2)
        (nil? j-res)
        (let [j-sum  (reduce + 0 (map :weight j-res))
              jg-sum (reduce + 0.0 (map #(.getWeight %) jg-res))]
          (and (= 2 (count j-res))
               (bridge/approx= j-sum jg-sum)))))))

(defspec binary-lifting-lca-matches-jgrapht 60
  ;; Cross-checked against EulerTourRMQLCAFinder & HeavyPathLCAFinder
  ;; (JGraphT 1.5.3 BinaryLiftingLCAFinder has a bug on deep chains, e.g. returning 1 for LCA(6,5) on 0-5, 0-1-2-3-4-6)
  (prop/for-all [tree (g/gen-tree 2 20)]
    (let [jg     (bridge/jaal->jgrapht tree)
          j-lca  (pf/lca-preprocess tree 0)
          jg-rmq (EulerTourRMQLCAFinder. jg 0)
          jg-hp  (HeavyPathLCAFinder. jg 0)
          ns     (keys (:nodes tree))]
      (every? (fn [u]
                (every? (fn [v]
                          (= (pf/lca j-lca u v)
                             (.getLCA jg-rmq u v)
                             (.getLCA jg-hp u v)))
                        ns))
              ns))))

(defspec chinese-postman-matches-jgrapht 50
  (prop/for-all [gr (g/gen-connected-undirected 2 10 14 (gen/choose 1 25))]
    (let [jg     (bridge/jaal->jgrapht gr)
          j-cpp  (pf/chinese-postman gr)
          jg-cpp (.getCPPSolution (ChinesePostman.) jg)]
      (and (some? j-cpp)
           (bridge/approx= (:weight j-cpp) (.getWeight jg-cpp))))))

(defspec unweighted-bfs-and-bidirectional-bfs-match-jgrapht 80
  (prop/for-all [gr (gen/bind (gen/elements [:directed :undirected])
                              #(g/gen-simple-graph % 2 16 35 (gen/return 1)))]
    (let [jg      (bridge/jaal->jgrapht gr)
          src     0
          dst     (dec (jaal/order gr))
          j-bfs   (pf/shortest-path-unweighted gr src dst)
          j-bibfs (pf/bidirectional-bfs gr src dst)
          jg-bfs  (.getPath (BFSShortestPath. jg) src dst)]
      (if (nil? jg-bfs)
        (and (nil? j-bfs) (nil? j-bibfs))
        (let [expected-hops (.getLength jg-bfs)]
          (and (some? j-bfs)
               (some? j-bibfs)
               (= (:weight j-bfs) expected-hops)
               (= (:weight j-bibfs) expected-hops)
               (= (dec (count (:nodes j-bfs))) expected-hops)
               (= (dec (count (:nodes j-bibfs))) expected-hops)))))))

(defspec a-star-with-admissible-heuristic-matches-jgrapht 80
  (prop/for-all [[gr coords]
                 (gen/bind
                  (gen/elements [:directed :undirected])
                  (fn [kind]
                    (gen/bind
                     (gen/choose 2 14)
                     (fn [n]
                       (gen/let [pts   (gen/vector (gen/tuple (gen/choose 0 20) (gen/choose 0 20)) n)
                                 edges (gen/vector
                                        (gen/tuple (gen/choose 0 (dec n))
                                                   (gen/choose 0 (dec n))
                                                   (gen/choose 0 10))
                                        0 30)]
                         (let [dist (fn [u v]
                                      (let [[x1 y1] (nth pts u)
                                            [x2 y2] (nth pts v)
                                            dx (- x1 x2)
                                            dy (- y1 y2)]
                                        (Math/sqrt (+ (* dx dx) (* dy dy)))))
                               g0   (reduce jaal/add-node
                                            (if (= kind :directed) (jaal/directed) (jaal/undirected))
                                            (range n))
                               g1   (reduce (fn [acc [u v slack]]
                                              (if (= u v)
                                                acc
                                                (jaal/add-edge acc u v (+ (dist u v) slack))))
                                            g0
                                            edges)]
                           [g1 pts]))))))]
    (let [jg    (bridge/jaal->jgrapht gr)
          src   0
          dst   (dec (jaal/order gr))
          h-fn  (fn [u v]
                  (let [[x1 y1] (nth coords u)
                        [x2 y2] (nth coords v)
                        dx (- x1 x2)
                        dy (- y1 y2)]
                    (Math/sqrt (+ (* dx dx) (* dy dy)))))
          jg-h  (reify AStarAdmissibleHeuristic
                  (getCostEstimate [_ u v] (double (h-fn u v))))
          j-res (pf/a-star gr src dst h-fn)
          jg-p  (.getPath (AStarShortestPath. jg jg-h) src dst)]
      (if (nil? jg-p)
        (nil? j-res)
        (and (some? j-res)
             (bridge/approx= (:weight j-res) (.getWeight jg-p) 1e-5))))))

(defspec all-simple-paths-match-jgrapht 60
  (prop/for-all [gr    (g/gen-simple-graph :directed 2 8 18 (gen/return 1))
                 depth (gen/choose 1 6)]
    (let [jg     (bridge/jaal->jgrapht gr)
          src    0
          dst    (dec (jaal/order gr))
          jg-adp (AllDirectedPaths. jg)
          j-all  (set (pf/all-simple-paths gr src dst))
          jg-all (set (map #(vec (.getVertexList %))
                           (.getAllPaths jg-adp src dst true nil)))
          j-bnd  (set (pf/all-simple-paths gr src dst {:max-depth depth}))
          jg-bnd (set (map #(vec (.getVertexList %))
                           (.getAllPaths jg-adp src dst true (Integer/valueOf (int depth)))))]
      (and (= j-all jg-all)
           (= j-bnd jg-bnd)))))

(defspec all-shortest-paths-match-jgrapht 60
  (prop/for-all [gr (g/gen-simple-graph :directed 2 8 18 (gen/choose 1 5))]
    (let [jg      (bridge/jaal->jgrapht gr)
          src     0
          dst     (dec (jaal/order gr))
          j-res   (pf/all-shortest-paths gr src dst)
          jg-best (.getPath (DijkstraShortestPath. jg) src dst)]
      (if (nil? jg-best)
        (empty? j-res)
        (let [best-w (.getWeight jg-best)
              jg-all (.getAllPaths (AllDirectedPaths. jg) src dst true nil)
              jg-opt (set (keep (fn [p]
                                  (when (bridge/approx= (.getWeight p) best-w)
                                    (vec (.getVertexList p))))
                                jg-all))]
          (and (= (set (map :nodes j-res)) jg-opt)
               (every? #(bridge/approx= (:weight %) best-w) j-res)))))))
