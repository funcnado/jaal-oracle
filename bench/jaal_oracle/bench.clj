(ns jaal-oracle.bench
  "Repeatable head-to-head benchmark suite comparing Jaal against JGraphT 1.5.3
   on identical deterministic graphs (same JVM).

   Run all benchmarks:
     clojure -M:bench

   Filter by substring (case-insensitive):
     clojure -M:bench dinic pagerank simplex"
  (:require [clojure.string :as str]
            [jaal.centrality :as cent]
            [jaal.community :as comm]
            [jaal.connectivity :as conn]
            [jaal.core :as jaal]
            [jaal.csr :as csr]
            [jaal.dag :as dag]
            [jaal.flow :as flow]
            [jaal.generator.classic :as classic]
            [jaal.link-prediction :as lp]
            [jaal.mst :as mst]
            [jaal.pathfinding :as pf]
            [jaal.property :as prop]
            [jaal.traversal :as trav])
  (:import [java.util HashMap Iterator]
           [java.util.function Function]
           [org.jgrapht Graph GraphMetrics]
           [org.jgrapht.alg.connectivity BiconnectivityInspector GabowStrongConnectivityInspector]
           [org.jgrapht.alg.flow DinicMFImpl EdmondsKarpMFImpl]
           [org.jgrapht.alg.flow.mincost CapacityScalingMinimumCostFlow
            MinimumCostFlowProblem$MinimumCostFlowProblemImpl]
           [org.jgrapht.alg.linkprediction AdamicAdarIndexLinkPrediction]
           [org.jgrapht.alg.planar BoyerMyrvoldPlanarityInspector]
           [org.jgrapht.alg.scoring Coreness PageRank]
           [org.jgrapht.alg.shortestpath AllDirectedPaths DijkstraShortestPath]
           [org.jgrapht.alg.spanning KruskalMinimumSpanningTree PrimMinimumSpanningTree]
           [org.jgrapht.graph DefaultDirectedWeightedGraph DefaultWeightedEdge SimpleWeightedGraph]
           [org.jgrapht.traverse BreadthFirstIterator DepthFirstIterator TopologicalOrderIterator]))

(defn- rng-next
  ^long [^long s]
  (bit-and (+ (* s 1103515245) 12345) 2147483647))

(defn- lcg-edges
  [cnt seed n no-self? fixed-w]
  (loop [rem cnt
         s0  (long seed)
         acc (transient [])]
    (if (zero? rem)
      (persistent! acc)
      (let [s1 (rng-next s0)
            s2 (rng-next s1)
            s3 (rng-next s2)
            u  (mod s1 n)
            v  (mod s2 n)
            w  (if (nil? fixed-w) (inc (mod s3 100)) fixed-w)]
        (if (and no-self? (= u v))
          (recur (dec rem) s3 acc)
          (recur (dec rem) s3 (conj! acc [u v w])))))))

(defn- build-jgrapht
  ^Graph [directed? edges]
  (let [^Graph g (if directed?
                   (DefaultDirectedWeightedGraph. DefaultWeightedEdge)
                   (SimpleWeightedGraph. DefaultWeightedEdge))]
    (doseq [[u v w] edges]
      (.addVertex g u)
      (.addVertex g v)
      (let [e (or (.getEdge g u v) (.addEdge g u v))]
        (when e (.setEdgeWeight g e (double w)))))
    g))

(defn- count-iter
  ^long [^Iterator it]
  (loop [c 0]
    (if (.hasNext it)
      (do (.next it) (recur (inc c)))
      c)))

(defn- gen-mcf-layered
  [seed layers width]
  (let [n (+ 2 (* layers width))
        s-node 0
        t-node (dec n)
        [edges _]
        (reduce
         (fn [[acc st] [u v]]
           (let [st1 (rng-next st)
                 st2 (rng-next st1)]
             [(conj acc [u v (+ 10 (mod st1 25)) (+ 1 (mod st2 20))]) st2]))
         [[] (long seed)]
         (concat
          (for [j (range width)] [s-node (inc j)])
          (for [l (range (dec layers))
                j (range width)
                dj [-1 0 1]
                :let [nj (+ j dj)]
                :when (<= 0 nj (dec width))]
            [(+ 1 (* l width) j) (+ 1 (* (inc l) width) nj)])
          (for [j (range width)] [(+ 1 (* (dec layers) width) j) t-node])))
        amt   (* width 8)
        nodes (-> (zipmap (range n) (repeat 0))
                  (assoc s-node (- amt))
                  (assoc t-node amt))]
    {:nodes nodes :edges edges}))

(defn- solve-jgrapht-mcf
  [{:keys [nodes edges]}]
  (let [g    (DefaultDirectedWeightedGraph. DefaultWeightedEdge)
        caps (HashMap.)]
    (doseq [[u _] nodes] (.addVertex g u))
    (doseq [[u v cap cost] edges]
      (let [e (.addEdge g u v)]
        (.setEdgeWeight g e (double cost))
        (.put caps e (int cap))))
    (let [sup-fn (reify Function (apply [_ v] (int (- (get nodes v 0)))))
          low-fn (reify Function (apply [_ _] (int 0)))
          cap-fn (reify Function (apply [_ e] (.get caps e)))
          prob   (MinimumCostFlowProblem$MinimumCostFlowProblemImpl. g sup-fn cap-fn low-fn)]
      (Math/round (.getCost (.getMinimumCostFlow (CapacityScalingMinimumCostFlow.) prob))))))

(defn- bench-one
  [f]
  (let [w-end (+ (System/nanoTime) 500000000)]
    (while (< (System/nanoTime) w-end) (f)))
  (let [t-end (+ (System/nanoTime) 500000000)
        [check times]
        (loop [acc (transient []) last-r nil]
          (let [t0 (System/nanoTime)]
            (if (and (>= t0 t-end) (>= (count acc) 15))
              [last-r (persistent! acc)]
              (let [r  (f)
                    t1 (System/nanoTime)]
                (recur (conj! acc (- t1 t0)) r)))))
        n-runs (count times)
        sorted (sort times)]
    [(/ (double (nth sorted (quot n-runs 2))) 1e6) check]))

(defn -main
  "Runs the Jaal vs JGraphT 1.5.3 benchmark suite."
  [& args]
  (let [filters    (map str/lower-case args)
        edges-5k   (lcg-edges 20000 42 5000 true nil)
        edges-2k   (lcg-edges 10000 42 2000 true nil)
        edges-1k-u (lcg-edges 8000  42 1000 true nil)
        edges-1k-d (lcg-edges 8000  42 1000 true 1)
        dag-edges  (vec (for [[u v w] edges-2k
                              :let [[a b] (if (< u v) [u v] [v u])]
                              :when (< a b)]
                          [a b w]))
        flow-edges (vec (concat
                         (for [j (range 20)] [0 (inc j) (+ 10 (mod (* 7 j) 20))])
                         (for [l (range 9) j (range 20) dj [-1 0 1]
                               :let [nj (+ j dj)]
                               :when (<= 0 nj 19)]
                           [(+ 1 (* l 20) j) (+ 1 (* (inc l) 20) nj) (+ 5 (mod (+ (* 3 l) (* 5 j) nj) 15))])
                         (for [j (range 20)] [(+ 1 (* 9 20) j) 201 (+ 10 (mod (* 11 j) 20))])))
        mcf-net    (gen-mcf-layered 42 8 15)
        j-mcf      (let [g0 (reduce-kv (fn [g u d] (jaal/add-node g u d)) (jaal/directed) (:nodes mcf-net))]
                     (reduce (fn [g [u v c k]] (jaal/add-edge g u v {:capacity c :cost k})) g0 (:edges mcf-net)))
        grid-10x10 (classic/grid-2d 10 10)
        grid-edges (vec (for [[u nbrs] (:out-edges grid-10x10) [v w] nbrs :when (< u v)] [u v w]))
        grid6-edges (vec (for [r (range 6)
                               c (range 6)
                               [dr dc] [[0 1] [1 0]]
                               :let [nr (+ r dr) nc (+ c dc)]
                               :when (and (< nr 6) (< nc 6))]
                           [(+ (* r 6) c) (+ (* nr 6) nc) 1]))

        j-2k       (jaal/from-edges :directed edges-2k)
        c-2k       (csr/from-graph j-2k)
        jg-2k      (build-jgrapht true edges-2k)
        j-dag      (jaal/from-edges :directed dag-edges)
        c-dag      (csr/from-graph j-dag)
        jg-dag     (build-jgrapht true dag-edges)
        j-1k-u     (jaal/from-edges :undirected edges-1k-u)
        c-1k-u     (csr/from-graph j-1k-u)
        jg-1k-u    (build-jgrapht false edges-1k-u)
        j-1k-d     (jaal/from-edges :directed edges-1k-d)
        c-1k-d     (csr/from-graph j-1k-d)
        jg-1k-d    (build-jgrapht true edges-1k-d)
        j-flow     (jaal/from-edges :directed flow-edges)
        c-flow     (csr/from-graph j-flow)
        jg-flow    (build-jgrapht true flow-edges)
        jg-grid    (build-jgrapht false grid-edges)
        j-grid6    (jaal/from-edges :directed grid6-edges)
        jg-grid6   (build-jgrapht true grid6-edges)
        lp-pairs   (vec (for [u (range 100) v (range (inc u) 200) :when (not= u v)] [u v]))
        jg-aa      (AdamicAdarIndexLinkPrediction. jg-1k-u)

        rows
        [["from-edges (5k V, 20k E)"
          #(jaal/edge-count (jaal/from-edges :directed edges-5k))
          #(csr/edge-count (csr/from-edges :directed 5000 edges-5k))
          #(.size (.edgeSet (build-jgrapht true edges-5k)))]
         ["bfs (2k V, 10k E)"
          #(count (trav/bfs j-2k 0))
          #(count (trav/bfs c-2k 0))
          #(count-iter (BreadthFirstIterator. jg-2k 0))]
         ["dfs (2k V, 10k E)"
          #(count (trav/dfs j-2k 0))
          #(count (trav/dfs c-2k 0))
          #(count-iter (DepthFirstIterator. jg-2k 0))]
         ["dijkstra (2k V, early hit)"
          #(:weight (pf/dijkstra j-2k 0 1999))
          #(long (:weight (pf/dijkstra c-2k 0 1999)))
          #(long (.getWeight (.getPath (DijkstraShortestPath. jg-2k) 0 1999)))]
         ["dijkstra-all (2k V, SSSP)"
          #(count (pf/single-source-distances j-2k 0))
          #(count (pf/single-source-distances c-2k 0))
          #(let [sp (.getPaths (DijkstraShortestPath. jg-2k) 0)]
             (count (filter (fn [v] (Double/isFinite (.getWeight sp v))) (.vertexSet jg-2k))))]
         ["scc (2k V, 10k E)"
          #(count (conn/tarjan j-2k))
          #(count (conn/tarjan c-2k))
          #(.size (.stronglyConnectedSets (GabowStrongConnectivityInspector. jg-2k)))]
         ["condensation (2k V, 10k E)"
          #(dag/order (:dag (conn/condensation j-2k)))
          #(dag/order (:dag (conn/condensation c-2k)))
          #(.size (.vertexSet (.getCondensation (GabowStrongConnectivityInspector. jg-2k))))]
         ["biconnected-comps (1k V, 8k E)"
          #(count (conn/biconnected-components j-1k-u))
          #(count (conn/biconnected-components c-1k-u))
          #(count (filter (fn [b] (pos? (.size (.edgeSet b))))
                          (.getBlocks (BiconnectivityInspector. jg-1k-u))))]
         ["all-simple-paths (6x6 grid)"
          #(count (pf/all-simple-paths j-grid6 0 35))
          nil
          #(.size (.getAllPaths (AllDirectedPaths. jg-grid6) 0 35 true nil))]
         ["topsort (2k V, 10k E DAG)"
          #(count (trav/topological-sort j-dag))
          #(count (trav/topological-sort c-dag))
          #(count-iter (TopologicalOrderIterator. jg-dag))]
         ["core-numbers (1k V, 8k E)"
          #(count (conn/core-numbers j-1k-u))
          #(count (conn/core-numbers c-1k-u))
          #(.size (.getScores (Coreness. jg-1k-u)))]
         ["bridges+ap (1k V, 8k E)"
          #(count (:bridges (conn/bridges-and-articulation-points j-1k-u)))
          #(count (:bridges (conn/bridges-and-articulation-points c-1k-u)))
          #(.size (.getBridges (BiconnectivityInspector. jg-1k-u)))]
         ["triangles (1k V, 8k E)"
          #(comm/count-triangles j-1k-u)
          #(comm/count-triangles c-1k-u)
          #(GraphMetrics/getNumberOfTriangles jg-1k-u)]
         ["adamic-adar (1k V, 15k pairs)"
          #(long (reduce (fn [s [u v]] (+ s (lp/adamic-adar j-1k-u u v))) 0.0 lp-pairs))
          #(long (reduce (fn [s [u v]] (+ s (lp/adamic-adar c-1k-u u v))) 0.0 lp-pairs))
          #(long (reduce (fn [s [u v]] (+ s (.predict jg-aa u v))) 0.0 lp-pairs))]
         ["kruskal-mst (1k V, 8k E)"
          #(:total-weight (mst/kruskal j-1k-u))
          nil
          #(long (.getWeight (.getSpanningTree (KruskalMinimumSpanningTree. jg-1k-u))))]
         ["prim-mst (1k V, 8k E)"
          #(:total-weight (mst/prim j-1k-u))
          nil
          #(long (.getWeight (.getSpanningTree (PrimMinimumSpanningTree. jg-1k-u))))]
         ["edmonds-karp (202 V, ~600 E)"
          #(:max-flow (flow/edmonds-karp j-flow 0 201))
          nil
          #(long (.getMaximumFlowValue (EdmondsKarpMFImpl. jg-flow) 0 201))]
         ["dinic (202 V, ~600 E)"
          #(:max-flow (flow/dinic j-flow 0 201))
          #(long (:max-flow (flow/dinic c-flow 0 201)))
          #(long (.getMaximumFlowValue (DinicMFImpl. jg-flow) 0 201))]
         ["network-simplex (122 V, 336 E)"
          #(:cost (flow/network-simplex j-mcf))
          nil
          #(solve-jgrapht-mcf mcf-net)]
         ["pagerank (1k V, 8k E, 20it)"
          #(count (cent/pagerank j-1k-d {:damping 0.85 :max-iterations 20 :tolerance 1e-4}))
          #(count (cent/pagerank c-1k-d {:damping 0.85 :max-iterations 20 :tolerance 1e-4}))
          #(.size (.getScores (PageRank. jg-1k-d 0.85 20 1e-4)))]
         ["planar? true (10x10 grid)"
          #(prop/planar? grid-10x10)
          nil
          #(.isPlanar (BoyerMyrvoldPlanarityInspector. jg-grid))]]
        selected (cond->> rows
                   (seq filters)
                   (filter (fn [[label _ _ _]]
                             (let [lc (str/lower-case label)]
                               (some #(str/includes? lc %) filters)))))]
    (println (str "\nJaal (Graph & CSRGraph) vs JGraphT 1.5.3 — Clojure " (clojure-version) " / JVM " (System/getProperty "java.version")))
    (println (format "%-30s | %9s | %9s | %9s | %12s | %s"
                     "Benchmark" "Graph ms" "CSR ms" "JGraphT" "Best vs JGT" "Checks"))
    (println (apply str (repeat 102 "-")))
    (doseq [[label fj fc fjg] selected]
      (let [[tj cj]   (bench-one fj)
            [tc cc]   (when fc (bench-one fc))
            [tjg cjg] (bench-one fjg)
            best-t    (if tc (min tj tc) tj)
            best-lbl  (if (and tc (<= tc tj)) "CSR" "jaal")
            ratio     (if (<= best-t tjg)
                        (format "%s %.2fx" best-lbl (/ tjg best-t))
                        (format "JGT %.2fx" (/ best-t tjg)))]
        (println (format "%-30s | %9.3f | %9s | %9.3f | %12s | %s%s / %s"
                         label tj
                         (if tc (format "%.3f" tc) "—")
                         tjg ratio cj
                         (if cc (str "/" cc) "")
                         cjg))
        (flush)))))
