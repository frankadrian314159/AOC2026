(ns day6
  (:require [clojure.java.io :as io]
            [clojure.math :as math]
            ;[clojure.math.combinatorics :as comb]
            [clojure.set :as set]
            [clojure.string :as s]
            [clojure.test :refer [deftest is]]
            [instaparse.core :as insta]))

(defn spy [label x] (println label x) x)

(def parse-graph (insta/parser (io/resource "parse-graph.ip")))

(defn expand-edges [[_ from & targets]]
  (map (fn [to] [(parse-long from) (parse-long to)]) targets))

(defn parse-file [file]
  (->> file
       slurp;
       parse-graph
       ;(spy "Graph: ")
       (map expand-edges)
       (apply concat)))

(defn node-set [graph]
  (into #{} cat graph))

(deftest test-parse-file
  ;(is (= '([7 8] [6 9] [6 8] [1 4] [1 6] [5 7] [5 6] [5 2] [9 2] [9 4] [3 1] [8 3]) (parse-file (io/resource "test.txt"))))
  ;(is (= '{1 2 3 4 5 6 7 8 9} (node-set (parse-file (io/resource "test.txt")))))
  ;(is (= 1681 (count (node-set (parse-file (io/resource "input.txt"))))))
  (is (= nil (parse-file (io/resource "input.txt")))))

(defn find-adjacent [edge node] (if (= (first edge) node) (second edge) (when (= (second edge) node) (first edge))))
(defn find-edges-with-node [edges node] (set (filter #(find-adjacent % node) edges)))
(defn find-edges-with-nodes [edges nodes] (set (mapcat #(find-edges-with-node edges %) nodes)))
(defn find-single-type-edges [edges ns] (set (filter (fn [edge] (and (ns (first edge)) (ns (second edge)))) edges)))
(defn find-mixed-type-edges [edges ns1 ns2] (set (filter (fn [edge] (or (and (ns1 (first edge)) (ns2 (second edge))) (and (ns2 (first edge)) (ns1 (second edge))))) edges)))
(defn neighbors [edges node] (set (map #(find-adjacent % node) (find-edges-with-node edges node))))

(deftest test-neighbors
  (let [edges (parse-file (io/resource "test.txt"))]
    (is (= '([7 8] [5 7]) (find-edges-with-node  edges 7)))
    (is (= '(8 5) (neighbors edges 7)))))

(defn find-corners [edges] (set (filter #(= 2 (count (neighbors edges %))) (node-set edges))))
(defn find-borders [edges] (set (filter #(= 3 (count (neighbors edges %))) (node-set edges))))
(defn find-interiors [edges] (set (filter #(= 4 (count (neighbors edges %))) (node-set edges))))

(deftest test-find-corners-interiors-and-borders
  (let [edges (parse-file (io/resource "test.txt"))
        big-edges (parse-file (io/resource "input.txt"))]
    (is (= #{7 3 4 2} (find-corners edges)))
    (is (= #{9 5 1 8} (find-borders edges)))
    (is (= #{6} (find-interiors edges)))
    (is (= #{55 252 678 1567} (find-corners big-edges)))))

(defn center [size nodes edges]
  (if (= size 1)
    (first nodes)
    (let [corners (find-corners edges)
          borders (find-borders edges)
          interior-nodes (find-interiors edges)
          interior-edges (find-single-type-edges edges interior-nodes)]
      (center (- size 2) interior-nodes interior-edges))))

(defn day6-1 [filename]
  (let [edges (parse-file (io/resource filename))
        nodes (node-set edges)
        ct (int (math/sqrt (count nodes)))]
    (center ct nodes edges)))

(defn find-loop [edges loop node]
  ;(println "in find-loop " edges loop node)
  (let [[n1 n2 :as edge] (first (find-edges-with-node edges node))
        next (if (= node n1) n2 n1)]
    (if (not (seq edges))
      (reverse loop)
      (find-loop (disj edges edge)
                 (conj loop next)
                 next))))

(defn add-vec [v1 v2] [(+ (first v1) (first v2)) (+ (second v1) (second v2))])

(defn fill [dir idx m elems]
  (if (not (seq elems))
    m
    (fill dir (add-vec dir idx) (assoc m idx (first elems)) (rest elems))))

(defn place-ring [ct ring-number m ring]
  (println ct ring-number)
  (let [partitioned-ring (if (= 1 ct) ring (partition (dec ct) ring))]
    (if (= 1 ct)
      (spy (str "placed ring " ring-number) (assoc m [ring-number ring-number] (first ring)))
      (let [o ring-number
            e (+ o (dec ct))
            [a b c d] partitioned-ring]
        (->> m
             (#(fill [1 0]  [o o] % a))
             (#(fill [0 1]  [e o] % b))
             (#(fill [-1 0] [e e] % c))
             (#(fill [0 -1] [o e] % d)))))))

(defn layout [ct ring-number nodes edges frontier r node-map]
  ; exterior ring
  (if (not (seq frontier))
    (let [corners (find-corners edges)
          borders (find-borders edges)
          exteriors (set/union corners borders)
          interiors (find-interiors edges)
          frontier-edges (find-mixed-type-edges edges interiors exteriors)
          exterior-edges (find-single-type-edges edges exteriors)
          interior-edges (set (find-single-type-edges edges interiors))
          nw (first corners)
          ring (find-loop exterior-edges [] nw)]
      (layout (- ct 2) (inc ring-number) interiors interior-edges frontier-edges ring (place-ring ct ring-number node-map ring)))
    ;center
    (if (= 1 ct)
      (let [center (first nodes)
              ;_ (println "center " center)
            ]
        (place-ring ct ring-number node-map [center]))
      ;interior-rings
      (let [interior-ring (distinct (filter identity (map #(let [[n1 n2] (first (find-edges-with-node frontier %))] (if (= n1 %) n2 n1)) r)))
            exteriors (set interior-ring)
            interiors (set/difference nodes exteriors)
            interior-edges (find-single-type-edges edges interiors)
            frontier-edges (find-mixed-type-edges edges exteriors interiors)]
        (layout (- ct 2) (inc ring-number) interiors interior-edges frontier-edges interior-ring (place-ring ct ring-number node-map interior-ring))))))

(defn- max-coordinate
  "Largest x or y in a square grid holding one entry per light."
  [m]
  (dec (long (math/sqrt (count m)))))

(defn rotate
  "Rotates a node -> [x y] map by a quarter turn."
  [m]
  (let [ct (max-coordinate m)]
    (update-vals m (fn [[x y]] [(- ct y) x]))))

(defn flip
  "Mirrors a node -> [x y] map, replacing each y with its opposite."
  [m]
  (let [ct (max-coordinate m)]
    (update-vals m (fn [[x y]] [x (- ct y)]))))

(defn match-coords123
  "Shifts m so that light 1 lands on t1. If lights 2 and 3 then land on t2 and
  t3, returns the shifted position of light 2026; otherwise returns nil."
  [t1 t2 t3 m]
  (let [shift (mapv - t1 (m 1))]
    (when (and (= t2 (mapv + (m 2) shift))
               (= t3 (mapv + (m 3) shift)))
      (mapv + (m 2026) shift))))

(defn day6-2 [filename]
  (let [edges (parse-file (io/resource filename))
        nodes (node-set edges)
        _ (println (count nodes))
        ct (int (math/sqrt (count nodes)))
        m (set/map-invert (layout ct 0 nodes edges #{} [] {}))
        layouts (reductions (fn [acc f] (f acc)) m [rotate rotate rotate flip rotate rotate rotate])]
    (some #(match-coords123 [47 30] [29 59] [56 35] %) layouts)))


(deftest test-day6-1-and-day6-2
  ;(is (= 6 (day6-1 "test.txt")))
  ;(is (= 1142 (day6-1 "input.txt")))
  ;(is (= nil (day6-2 "test.txt")))
  (is (= [35 57] (day6-2 "input.txt"))))