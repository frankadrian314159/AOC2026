(ns day10
  (:require [clojure.java.io :as io]
            ;[clojure.math :as math]
            [clojure.math.combinatorics :as comb]
            [clojure.set :as set]
            [clojure.string :as s]
            [clojure.test :refer [deftest is]]
            ;[instaparse.core :as insta]
            ))

(defn spy [label x] (println label x) x)

(defn third [x] (nth x 2))
(defn fourth [x] (nth x 3))

(defn print-row [row] (println row))

(defn print-grid [label grid]
  ;(println "in print-grid: " grid)
  (println label)
  (dorun (map print-row grid)))

(defn split-rows [string]
  ;(println "in split-rows - string: " string)
  (->> string
       (map identity)))

(defn parse-grid [string]
  (->> string
       ((fn [grid-string] (s/split grid-string #"\r?\n")))
       (map split-rows)
       (mapv vec)))

(defn parse-file [file]
  (->> file
       slurp
       ((fn [file-string] (s/split file-string #"\r?\n\r?\n")))
       (mapv parse-grid)))

(deftest test-parse-file
  (is (= 3 (count (parse-file (io/resource "test1.txt"))))))

(defn get-grid [grid [x y]] (get-in grid [y x]))

(defn U [[x y]] [x (dec y)])
(defn D [[x y]] [x (inc y)])
(defn R [[x y]] [(inc x) y])
(defn L [[x y]] [(dec x) y])

(defn U2 [grid [x y]]
  (let [new-loc [x (dec y)]] 
        (if (= \# (get-grid grid new-loc)) [x y] new-loc)))
(defn D2 [grid [x y]]
  (let [new-loc [x (inc y)]]
    (if (= \# (get-grid grid new-loc)) [x y] new-loc)))
(defn R2 [grid [x y]]
  (let [new-loc [(inc x) y]]
    (if (= \# (get-grid grid new-loc)) [x y] new-loc)))
(defn L2 [grid [x y]]
  (let [new-loc [(dec x) y]]
    (if (= \# (get-grid grid new-loc)) [x y] new-loc)))

(defn valid-coord [grid [x y]] (and (<= 0 x (dec (count (first grid)))) (<= 0 y (dec (count grid))) (#{\@ \S \.} (get-grid grid [x y]))))

(defn valid-coords [grid coords]
  (reduce (fn [acc val] (and acc val))
          true
          (map (fn [coord] (and (<= 0 (first coord) (dec (count (first grid))))
                                (<= 0 (second coord) (dec (count grid)))
                                (#{\@ \S \.} (get-grid grid coord)))) coords)))

(defn adjacent-coords [grid [x y]]
  (filterv (partial valid-coord grid)  [(U [x y]) (D [x y]) (R [x y]) (L [x y])]))


(defn all-grid-coords [grid] (map vec (comb/cartesian-product (range (dec (count (first grid)))) (range (dec (count grid))))))

(deftest test-all-grid-coords (is (= [0 0] (first (all-grid-coords (first (parse-file (io/resource "test1.txt"))))))))



(defn robot-coord [grid [x y]] (= \@ (get-grid grid [x y])))

(defn shelter-coord [grid [x y]] (= \S (get-grid grid [x y])))

(defn find-robots
  "Find the coordinates of all robots on the grid."
  [grid]
  (let [all-coords (mapv identity (comb/cartesian-product (range (count (first grid))) (range (count grid))))]
    (filterv (fn [coords] (robot-coord grid coords)) all-coords)))

(deftest test-find-robots
  (let [grid1 (first (parse-file (io/resource "test1.txt")))
        _ (print-grid "test1-1" grid1)
        grid2 (second (parse-file (io/resource "test1.txt")))
        _ (print-grid "test1-2" grid2)
        grid3 (third (parse-file (io/resource "test1.txt")))
        _ (print-grid "test1-3" grid3)]
    (is (= 19 (count (first grid1))))
    (is (= 7 (count grid1)))
    (is (= 3 (count (find-robots grid1))))
    (is (= '([1 1] [7 1] [13 1]) (find-robots grid1)))
    (is (= '([1 1] [7 1] [13 1] [19 1]) (find-robots grid2)))
    (is (= '([1 1] [9 1] [17 1]) (find-robots grid3)))))



(defn find-space
  "Find all of the reachable coordinates from robot-loc."
  [grid robot-loc]
  (loop [coords #{}
         frontier #{(vec robot-loc)}]
    (if (seq frontier)
      (let [check (first frontier)]
        ;(println coords frontier)
        (recur
         (set (conj coords check))
         (set (concat (set/difference (set (adjacent-coords grid check)) coords) (rest frontier)))))
      (set coords))))

(deftest test-find-space 
  (let [grid (first (parse-file (io/resource "test1.txt")))
        _ (print-grid "grid:" grid)
        space (find-space grid [1 1])]
    (is (and (space [1 1]) (space [5 5])))))

(defn find-shelters
  "Find all shelter coordinates in the space."
  [grid space]
 (set (filter #(shelter-coord grid %) space)))

(deftest test-find-shelters
   (let [grid (first (parse-file (io/resource "test1.txt")))
       _ (print-grid "grid:" grid)
       space (find-space grid [1 1])]
     (is (= #{[5 5]} (find-shelters grid space)))))

(defn manhattan-distance [[x1 y1] [x2 y2]] (+ (abs (- x2 x1)) (abs (- y2 y1))))

(defn make-new-node [grid node shelter-locs-set dir-fn]
  (let [dir-letter (condp = dir-fn 
                     U \U
                     D \D
                     R \R
                     L \L)
        path (str (second node) dir-letter)
        new-loc (dir-fn (first node))
        new-score (+ (apply min (map (partial manhattan-distance new-loc) shelter-locs-set)) (count path))]
    (when (valid-coord grid new-loc)
      [new-loc path new-score])))

(defn exact-distances
  "For one robot: a map from every cell of its space to the exact number of moves needed to reach
  one of the shelters. A move into a wall leaves the robot where it is, exactly as U2/D2/R2/L2 do.
  Found with one breadth-first search backwards from the shelters. Cells that cannot reach a
  shelter are absent from the map."
  [grid space shelters]
  (let [reverse-edges (reduce (fn [edges [from to]] (update edges to (fnil conj []) from))
                              {}
                              (for [from space
                                    dir-fn [U2 D2 R2 L2]
                                    :let [to (dir-fn grid from)]
                                    :when (not= to (vec from))]
                                [from to]))]
    (loop [dist (zipmap shelters (repeat 0))
           frontier (vec shelters)
           depth 1]
      (let [new-cells (->> frontier (mapcat reverse-edges) (remove dist) distinct)]
        (if (empty? new-cells)
          dist
          (recur (into dist (map vector new-cells (repeat depth))) new-cells (inc depth)))))))

(defn remaining-moves
  "Lower bound on the moves left: the largest exact distance of any one robot, because every
  command moves all robots at once. locs and distance-tables are in the same robot order."
  [distance-tables locs]
  (reduce max 0 (map (fn [table loc] (table loc)) distance-tables locs)))

(deftest test-exact-distances
  (let [grid1 (first (parse-file (io/resource "test1.txt")))
        grid3 (third (parse-file (io/resource "test1.txt")))
        table1 (exact-distances grid1 (find-space grid1 [1 1]) #{[5 5]})
        table3 (exact-distances grid3 (find-space grid3 [9 1]) #{[15 7]})]
    (is (= 0 (table1 [5 5])))
    (is (= 8 (table1 [1 1])))
    ;; every cell of the 17-cell space can reach the shelter
    (is (= 17 (count table1)))
    ;; Manhattan distance from [9 1] to [15 7] is 12, but the walls make it 24
    (is (= 24 (table3 [9 1])))
    ;; a cell of a different space has no distance
    (is (nil? (table1 [7 1])))))

(deftest test-remaining-moves
  (let [grid1 (first (parse-file (io/resource "test1.txt")))
        tables (mapv #(exact-distances grid1 (find-space grid1 %1) %2)
                     [[1 1] [7 1] [13 1]]
                     [#{[5 5]} #{[11 5]} #{[17 5]}])]
    (is (= 12 (remaining-moves tables (list [1 1] [7 1] [13 1]))))
    (is (= 0 (remaining-moves tables (list [5 5] [11 5] [17 5]))))))

(defn make-new-node2 [grid node distance-tables dir-fn]
  (let [dir-letter (condp = dir-fn
                     U2 \U
                     D2 \D
                     R2 \R
                     L2 \L)
        path (str (second node) dir-letter)
        ;_ (println "path: " path)
        new-loc-seq (map #(dir-fn grid %) (first node))
        ;_ (println "new-loc-seq: " new-loc-seq)
        new-score (+ (remaining-moves distance-tables new-loc-seq) (count path))
        ;_ (println "new-score: " new-score)
        ]
    (when (valid-coords grid new-loc-seq)
      [new-loc-seq path new-score])))

(defn shortest-path
  "Use an A* algorithm to find the shortest path in space from a robot to one of the shelters using UDLR moves."
  [grid robot-loc shelter-locs-set]
  (loop [node-list (list [robot-loc "" (apply min (map (partial manhattan-distance robot-loc) shelter-locs-set))])
         visited-set #{}]
    (let [node (first node-list)
          ;_ (println "node: " node)
          new-nodes (map (partial make-new-node grid node shelter-locs-set) [U D R L])
          ;_ (println "new-nodes: " new-nodes)
          new-node-list (sort-by third < (concat (rest node-list) (filter #(not (= nil %)) new-nodes)))
          ;_ (println "new-node-list: " new-node-list)
          new-visited (conj visited-set (first node))
          ;_ (println new-visited)
          ]
      (if (visited-set (first node))
        (recur (rest node-list) new-visited)
        (if (shelter-locs-set (first node))
          (second node)
          (recur new-node-list new-visited))))))

(defn node-order
  "Comparator for the open list: lowest score first. Ties are broken by the path string,
  which keeps distinct nodes distinct in the sorted set and makes the search deterministic."
  [a b]
  (compare [(third a) (second a)] [(third b) (second b)]))

(defn shortest-path2
  "Use an A* algorithm to find the shortest path in space that takes every robot to one of its
  shelters using UDLR moves. The open list is a sorted set, so taking the best node and adding
  new nodes are both logarithmic. The estimate of the moves left is the largest exact single-robot
  distance (see exact-distances), which respects the walls. Returns nil if there is no path."
  [grid robot-locs shelter-locs-set-list]
  (let [distance-tables (mapv (fn [robot shelters] (exact-distances grid (find-space grid robot) shelters))
                              robot-locs shelter-locs-set-list)]
    (when (every? true? (map (fn [table robot] (contains? table (vec robot))) distance-tables robot-locs))
      (loop [open (sorted-set-by node-order [robot-locs "" (remaining-moves distance-tables robot-locs)])
             visited-set #{}]
        (when-let [node (first open)]
          (let [open (disj open node)
                locs (first node)]
            (cond
              (visited-set locs) (recur open visited-set)
              (zero? (remaining-moves distance-tables locs)) (second node)
              :else (let [new-nodes (map (partial make-new-node2 grid node distance-tables) [U2 D2 R2 L2])]
                      (recur (into open (remove nil? new-nodes))
                             (conj visited-set locs))))))))))
    
(deftest test-shortest-path
  (let [grid1 (first (parse-file (io/resource "test1.txt")))]
    (is (= 8
           (count (shortest-path grid1 [1 1] #{[5 5]}))))
    (is (= 8
           (count (shortest-path grid1 [7 1]#{[11 5]}))))
    (is (= 12
           (count (shortest-path grid1 [13 1] #{[17 5]}))))))

(deftest test-shortest-path2
  (let [grid1 (first (parse-file (io/resource "test1.txt")))
        grid2 (second (parse-file (io/resource "test1.txt")))
        grid3 (third (parse-file (io/resource "test1.txt")))]
    (is (= 21
           (count (shortest-path2 grid1 (list [1 1] [7 1] [13 1]) (list #{[5 5]} #{[11 5]} #{[17 5]})))))
    (is (= 16
           (count (shortest-path2 grid2 (list [1 1] [7 1] [13 1] [19 1]) (list #{[5 5]} #{[11 5]} #{[17 5]} #{[23 5]})))))
    (is (= 34
           (count (shortest-path2 grid3 (list [1 1] [9 1] [17 1]) (list #{[7 7]} #{[15 7]} #{[23 7]})))))
    ;; the shelter at [11 5] is in a different space from the robot at [1 1], so there is no path
    (is (nil? (shortest-path2 grid1 (list [1 1]) (list #{[11 5]}))))))
    

(defn solve-mine [grid]  (let [robot-locs (find-robots grid)
                               _ (println "robot-locs: " robot-locs)
                               spaces (map #(find-space grid %) robot-locs)
                               _ (println "spaces: " spaces)
                               shelter-locs-sets-list (map #(set (find-shelters grid %)) spaces)
                               _ (println "ahelter-locs-sets-list: " shelter-locs-sets-list)
                               paths (map #((partial shortest-path grid) %1 %2) robot-locs shelter-locs-sets-list)
                               _ (println "paths: " paths)
                               shortest-path-lengths (map count paths)
                               _ (println "shortest-path-lengths: " shortest-path-lengths)]
                           (reduce + 0 shortest-path-lengths)))

(defn solve-mine2 [grid]  (let [robot-locs (find-robots grid)
                               _ (println "robot-locs: " robot-locs)
                               spaces (map #(find-space grid %) robot-locs)
                               _ (println "spaces: " spaces)
                               shelter-locs-sets-list (map #(set (find-shelters grid %)) spaces)
                               _ (println "ahelter-locs-sets-list: " shelter-locs-sets-list)
                               path (shortest-path2 grid robot-locs shelter-locs-sets-list)
                               _ (println "path: " path)]
                           (count path)))

(deftest test-solve-mine
  (let [mine1 (first (parse-file (io/resource "test1.txt")))
        mine2 (second (parse-file (io/resource "test1.txt")))
        mine3 (third (parse-file (io/resource "test1.txt")))]
    (is (= 28 (solve-mine mine1)))
    (is (= 36 (solve-mine mine2)))
    (is (= 48 (solve-mine mine3)))))

(deftest test-solve-mine2
  (let [mine1 (first (parse-file (io/resource "test1.txt")))
        mine2 (second (parse-file (io/resource "test1.txt")))
        mine3 (third (parse-file (io/resource "test1.txt")))]
    (is (= 21 (solve-mine2 mine1)))
    (is (= 16 (solve-mine2 mine2)))
    (is (= 34 (solve-mine2 mine3)))))

(defn day10-1 [file] (->> file (parse-file) (map solve-mine) (reduce * 1)))

(defn day10-2 [file] (->> file (parse-file) (map solve-mine2) (reduce * 1)))

(deftest test-day10-1
  (is (= 48384 (day10-1 (io/resource "test1.txt"))))
  (is (= 33525596160 (day10-1 (io/resource "input.txt")))))

(deftest test-day10-2
  (is (= 11424 (day10-2 (io/resource "test1.txt"))))
  (is (= 620928000 (day10-2 (io/resource "input.txt")))))