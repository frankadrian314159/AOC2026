(ns day9
  (:require [clojure.java.io :as io]
            ;[clojure.math :as math]
            [clojure.string :as s]
            [clojure.test :refer [deftest is]]
            ;[instaparse.core :as insta]
            ))

(defn spy [label x] (println label x) x)

(defn third [x] (nth x 2))
(defn fourth [x] (nth x 3))

(defn parse-layout [text]
  (->> text
       (s/split-lines)
       (mapv vec)))

(defn read-layout [file]
  (parse-layout (slurp file)))

(deftest test-parse-layout
  (is (= [[\F \- \7] [\| \# \|]] (parse-layout "F-7\n|#|"))))

(deftest test-read-layout
  (is (= [[\F \- \7] [\| \# \|] [\L \- \J]] (read-layout (io/resource "timing1.txt")))))

(def base-timings
  {\| 2
   \- 3
   \F 5
   \7 7
   \L 11
   \J 13
   \. 0
   \# 0})

(defn time-factor [c x y] (* (base-timings c) (+ 1 y (* 1000 x))))

(defn get-grid [grid x y]
  (get-in grid [y x]))

(defn time-to-print [layout]
  (reduce + (for [x (range (count (first layout)))
                  y (range (count layout))]
              (time-factor (get-grid layout x y) x y))))

(deftest test-time-to-print
  (let [layout0 (read-layout (io/resource "timing0.txt"))
        layout1 (read-layout (io/resource "timing1.txt"))
        layout2 (read-layout (io/resource "timing2.txt"))]
    (is (= 290521 (time-to-print layout0)))
    (is (= 50104 (time-to-print layout1)))
    (is (= 1853455 (time-to-print layout2)))))

(def shape-dirs
  "The two directions each trace shape connects."
  {\- #{:left :right}
   \| #{:up :down}
   \F #{:right :down}
   \7 #{:left :down}
   \L #{:right :up}
   \J #{:left :up}})

(def dir-offsets {:up [0 -1] :down [0 1] :left [-1 0] :right [1 0]})

(def opposite-dir {:up :down :down :up :left :right :right :left})

(defn fits?
  "Can the cell `c` have `neighbour` on its `side`? The two must agree on whether they connect through
  that side. A '.' is not known yet, so it fits anything; '#' and the edge of the board connect to nothing."
  [c side neighbour]
  (or (= c \.)
      (= neighbour \.)
      (= (contains? (shape-dirs c #{}) side)
         (contains? (shape-dirs neighbour #{}) (opposite-dir side)))))

(deftest test-fits?
  (is (fits? \F :right \-))
  (is (fits? \F :right \7))
  (is (not (fits? \F :right \#)))   ; F connects to the right, # connects to nothing
  (is (not (fits? \F :right \|)))   ; | has nothing on its left to meet F
  (is (fits? \F :up \-))            ; F has nothing above, and - has nothing below
  (is (not (fits? \F :up \|)))      ; | would connect down into F's top
  (is (fits? \# :left \7))
  (is (not (fits? \# :left \F)))
  (is (fits? \. :up \#))
  (is (fits? \F :down \.)))

(def adjacency-map
  (let [chars (cons \. (cons \# (keys shape-dirs)))]
    (into {} (for [c chars]
               [c (into {} (for [side (keys dir-offsets)]
                             [side (set (filter #(fits? c side %) chars))]))]))))

(deftest test-adjacency-map
  (is (= #{\| \F \7 \.} (:up (adjacency-map \|))))
  (is (= #{\- \7 \J \.} (:right (adjacency-map \F))))
  (is (= (set "-|F7LJ#.") (:left (adjacency-map \.)))))

(defn augmented-layout [layout]
  (let [horiz-edge (vec (repeat (+ 2 (count (first layout))) \#))]
    (vec (concat [horiz-edge] (map #(vec (concat [\#] % [\#])) layout) [horiz-edge]))))

(defn print-row [row] (println " " row))

(defn print-layout [layout]
  (dorun (map print-row layout)))

(comment
  (let [layout0 (read-layout (io/resource "timing0.txt"))
        layout1 (read-layout (io/resource "timing1.txt"))
        layout2 (read-layout (io/resource "timing2.txt"))]
    (dorun (print-layout layout0))
    (dorun (print-layout layout1))
    (dorun (print-layout layout2))))

(comment
  (let [layout0 (augmented-layout (read-layout (io/resource "timing0.txt")))
        layout1 (augmented-layout (read-layout (io/resource "timing1.txt")))
        layout2 (augmented-layout (read-layout (io/resource "timing2.txt")))]
    (dorun (print-layout layout0))
    (dorun (print-layout layout1))
    (dorun (print-layout layout2))))

(defn consistent? [layout x y]
  (let [allowed (adjacency-map (get-grid layout x y))]
    (and (contains? (:left  allowed) (get-grid layout (dec x) y))
         (contains? (:right allowed) (get-grid layout (inc x) y))
         (contains? (:up    allowed) (get-grid layout x (dec y)))
         (contains? (:down  allowed) (get-grid layout x (inc y))))))


(defn replace-grid-entry [layout c x y]
  (assoc-in layout [y x] c))

(deftest test-check-constraints
  (let [layout2 (augmented-layout (replace-grid-entry (read-layout (io/resource "test2.txt")) \F 0 0))]
    (is (consistent? layout2 1 1))))

(defn cells-where
  "The [x y] of every cell whose character satisfies `pred`."
  [layout pred]
  (for [y (range (count layout))
        x (range (count (first layout)))
        :when (pred (get-grid layout x y))]
    [x y]))

(defn dot-cells [layout] (cells-where layout #{\.}))

(defn pipe-cells [layout] (cells-where layout shape-dirs))

(defn neighbors [x y]
  (map (fn [[dx dy]] [(+ x dx) (+ y dy)]) (vals dir-offsets)))

(defn possible-shapes
  "The trace shapes that fit the four neighbours of the cell at x y."
  [layout x y]
  (set (filter (fn [shape]
                 (every? (fn [[side [dx dy]]]
                           (fits? shape side (get-grid layout (+ x dx) (+ y dy))))
                         dir-offsets))
               (keys shape-dirs))))

(defn propagate
  "Fill every '.' cell whose shape is forced, starting from the cells in `todo` and revisiting the
  neighbours of each cell that gets filled. Returns [layout filled-cells], or nil if some cell is left
  with no possible shape."
  [layout todo]
  (loop [layout layout
         todo (vec todo)
         filled []]
    (if (empty? todo)
      [layout filled]
      (let [[x y] (peek todo)
            todo (pop todo)]
        (if (= \. (get-grid layout x y))
          (let [shapes (possible-shapes layout x y)]
            (case (count shapes)
              0 nil
              1 (recur (replace-grid-entry layout (first shapes) x y)
                       (into todo (neighbors x y))
                       (conj filled [x y]))
              (recur layout todo filled)))
          (recur layout todo filled))))))

(defn deduce-layout
  "Fill in every '.' whose shape is forced (Part One). Returns nil if the layout is contradictory."
  [layout]
  (first (propagate layout (dot-cells layout))))

(defn remove-ends [coll] (vec (rest (butlast coll))))

(deftest test-remove-ends
  (is (= [2] (remove-ends [1 2 3]))))

(defn deaugment-layout [aug-layout]
  (vec (remove-ends (vec (map remove-ends aug-layout)))))

(defn part1-time [layout]
  (some-> layout augmented-layout deduce-layout deaugment-layout time-to-print))

(defn day9-1 [file]
  (part1-time (read-layout file)))

(deftest test-day9-1
  (is (= 50104 (part1-time (parse-layout "F-7\n|#|\nL-J"))))
  (is (= 1853455 (day9-1 (io/resource "test2.txt"))))
  (is (= 7968773085 (day9-1 (io/resource "input.txt")))))

(defn follow-loop
  "Walk the trace that passes through the cell at sx sy. Returns the number of cells in the closed
  loop it belongs to, or nil if the trace runs into a '.', a '#' or a neighbour that does not connect back."
  [layout sx sy]
  (let [step (fn [[x y dir]]
               (let [[dx dy] (dir-offsets dir)
                     next-x (+ x dx)
                     next-y (+ y dy)
                     next-dirs (shape-dirs (get-grid layout next-x next-y))]
                 (when (contains? next-dirs (opposite-dir dir))
                   [next-x next-y (first (disj next-dirs (opposite-dir dir)))])))
        start [sx sy (first (shape-dirs (get-grid layout sx sy)))]]
    (->> (iterate step start)
         (take-while some?)
         (map-indexed vector)
         (some (fn [[n [x y]]] (when (and (pos? n) (= [x y] [sx sy])) n))))))

(defn most-constrained-dot
  "The '.' cell with the fewest possible shapes, as [x y shapes], or nil if there are none left."
  [layout]
  (reduce (fn [best [x y]]
            (let [shapes (possible-shapes layout x y)
                  best (if (or (nil? best) (< (count shapes) (count (third best))))
                         [x y shapes]
                         best)]
              (if (= 2 (count (third best))) (reduced best) best)))
          nil
          (dot-cells layout)))

(defn try-shape
  "Put `shape` at x y and propagate. Returns the new layout, or nil if that leaves a cell with no
  possible shape or closes a loop that does not cover all `total` cells."
  [layout x y shape total]
  (when-let [[new-layout filled] (propagate (replace-grid-entry layout shape x y) (neighbors x y))]
    (when-not (some (fn [[fx fy]]
                      (let [n (follow-loop new-layout fx fy)]
                        (and n (not= n total))))
                    (conj filled [x y]))
      new-layout)))

(defn solve-loop
  "Fill in every '.' so that all the traces form one closed loop. Depth-first search over the shape of
  the most constrained '.', with propagation after each guess. Returns the filled layout, or nil if
  there is no such loop. The stack is explicit so a deep search cannot overflow the call stack."
  [layout]
  (let [total (count (cells-where layout #(not= \# %)))]
    (when-let [start (deduce-layout layout)]
      (loop [stack [start]]
        (when-let [lay (peek stack)]
          (let [stack (pop stack)
                [x y shapes] (most-constrained-dot lay)]
            (if (nil? x)
              (let [[px py] (first (pipe-cells lay))]
                (if (= total (follow-loop lay px py))
                  lay
                  (recur stack)))
              (recur (into stack (keep #(try-shape lay x y % total)) (reverse (sort shapes)))))))))))

(defn part2-time [layout]
  (some-> layout augmented-layout solve-loop deaugment-layout time-to-print))

(defn day9-2 [file]
  (part2-time (read-layout file)))

(deftest test-possible-shapes
  (let [between-f-and-7 (augmented-layout [[\F \. \7]])
        open-cell (augmented-layout [[\. \. \.] [\. \. \.] [\. \. \.]])]
    ;; F needs a trace to its right and 7 needs one to its left; the borders allow nothing vertical
    (is (= #{\-} (possible-shapes between-f-and-7 2 1)))
    ;; nothing constrains the centre, so every shape fits
    (is (= (set "-|F7LJ") (possible-shapes open-cell 2 2)))))

(deftest test-propagate
  ;; propagation gives the deduced boards of Part One
  (doseq [[damaged deduced] [["test1.txt" "timing0.txt"] ["test2.txt" "timing2.txt"]]]
    (is (= (augmented-layout (read-layout (io/resource deduced)))
           (deduce-layout (augmented-layout (read-layout (io/resource damaged)))))))
  ;; two F's facing each other leave no shape that fits between them
  (is (nil? (propagate (augmented-layout [[\F \. \F]]) [[2 1]]))))

(deftest test-follow-loop
  (is (= 8 (follow-loop (augmented-layout [[\F \- \7] [\| \# \|] [\L \- \J]]) 1 1)))
  (is (nil? (follow-loop (augmented-layout [[\F \- \7 \.]]) 1 1))))

(deftest test-solve-loop
  (let [expected (mapv vec ["F-7#F7"
                            "L7|FJ|"
                            "FJLJFJ"
                            "L7F7L7"
                            "FJ|L7|"
                            "L-J#LJ"])]
    (is (= expected (deaugment-layout (solve-loop (augmented-layout (read-layout (io/resource "test1.txt")))))))
    ;; a layout that cannot form a single loop has no solution
    (is (nil? (solve-loop (augmented-layout [[\F \. \F]]))))))

(deftest test-day9-2
  (is (= 662985 (day9-2 (io/resource "test1.txt"))))
  (is (= 2663193 (day9-2 (io/resource "test2.txt"))))
  (is (= 8783166222 (day9-2 (io/resource "input.txt")))))
