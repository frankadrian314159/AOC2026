(ns day9
  (:require [clojure.java.io :as io]
            ;[clojure.math :as math]
            [clojure.set :as set]
            [clojure.string :as s]
            [clojure.test :refer [deftest is]]
            ;[instaparse.core :as insta]
            ))

(defn spy [label x] (println label x) x)

(defn third [x] (nth x 2))
(defn fourth [x] (nth x 3))

(defn read-layout [file]
  (->> file
       slurp
       (s/split-lines)
       (map vec)
       (into [])))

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

(defn base-time-factor [c] (base-timings c nil))
(defn line-position-time-factor [c y] (* y (base-timings c nil)))
(defn row-time-factor [c x] (* 1000 x (base-timings c nil?)))

(defn time-factor [c x y] (+ (base-time-factor c) (line-position-time-factor c y) (row-time-factor c x)))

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

(def adjacency-map
  {\| {:up (set "|F7.") :down (set "|LJ.") :left (set "|J7.#") :right (set "|LF.#")}
   \- {:up (set "-JL.#") :down (set "-F7.#") :left (set "-FL.") :right (set "-7J.")}
   \F {:up (set "L-J.#") :down (set "|LJ.") :left (set "7J|.#") :right (set "-J7.")}
   \7 {:up (set "LJ-.#") :down (set "|LJ.") :left (set "-LF.") :right (set "FL|.#")}
   \L {:up (set "|F7.") :down (set "-F7.#") :left (set "|7J.#") :right (set "-J7.")}
   \J {:up (set "|F7.") :down (set "-F7.#") :left (set "-LF.") :right (set "|LF.#")}
   \# {:up (set "-LJ.#") :down (set "-F7.#") :left (set "|7J.#") :right (set "|LF.#")}
   \. {:up (set "-|F7LJ#.") :down (set "-|F7LJ#.") :left (set "-|F7LJ#.") :right (set "-|F7LJ#.")}})

(deftest test-adjacency-map
  (is (= #{\| \F \7 \.} (:up (adjacency-map \|))))
  (is (= #{\- \7 \J \.} (:right (adjacency-map \F)))))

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

(defn possible-shapes
  "The trace shapes that fit the four neighbours of the cell at x y."
  [layout x y]
  (let [up-set (:up (adjacency-map (get-grid layout x (inc y))))
        down-set (:down (adjacency-map (get-grid layout x (dec y))))
        left-set (:left (adjacency-map (get-grid layout (inc x) y)))
        right-set (:right (adjacency-map (get-grid layout (dec x) y)))]
    (set/difference (set/intersection up-set down-set left-set right-set) (set ".#"))))

(defn find-single-possibility [_ layout x y]
  (let [curr-trace (get-grid layout x y)]
    (if (= curr-trace \.)
      (let [intersect (possible-shapes layout x y)]
        (if (= 1 (count intersect)) (first intersect) curr-trace))
      curr-trace)))

(defn scan-row [layout y]
  (loop [curr-layout layout
         dir :right
         row (nth curr-layout y)
         idxs (range (if (= dir :right) 1 (dec (count row))) (if (= dir :right) (dec (count row)) 1) (if (= dir :right) 1 -1))]
    (let [;_ (println "scanning " dir)
          new-layout (reduce #(replace-grid-entry %1 (find-single-possibility dir %1 %2 y) %2 y) curr-layout idxs)
          ;_ (println "new-layout after row " y ":")
          ;_ (print-layout new-layout) 
          new-dir (if (= dir :right) :left :right)
          new-row (nth new-layout y)
          ;_ (println "new-row: " new-row)
          ]
      (if (= row new-row)
        new-layout
        (recur new-layout
               new-dir
               new-row
               (range (if (= new-dir :right) 1 (dec (count new-row))) (if (= new-dir :right) (dec (count new-row)) 1) (if (= new-dir :right) 1 -1)))))))

(defn scan-layout [layout]
  (loop [curr-layout layout
         dir :down
         idxs (range (if (= dir :down) 1 (dec (count layout))) (if (= dir :down) (dec (count layout)) 1) (if (= dir :down) 1 -1))]
    (let [;_ (println "scanning " dir)
          new-layout (reduce #(scan-row %1 %2) curr-layout idxs)
          new-dir (if (= dir :down) :up :down)]
      (if (= new-layout curr-layout)
        new-layout
        (recur new-layout
               new-dir
               (range (if (= dir :down) 1 (dec (count layout))) (if (= dir :down) (dec (count layout)) 1) (if (= dir :down) 1 -1)))))))

(defn remove-ends [coll] (vec (rest (butlast coll))))

(deftest test-remove-ends
  (is (= [2] (remove-ends [1 2 3]))))

(defn deaugment-layout [aug-layout]
  (vec (remove-ends (vec (map remove-ends aug-layout)))))

(defn day9-1 [file]
  (let [aug (augmented-layout (read-layout file))
        ;_ (print-layout aug)
        filled-layout (scan-layout aug)]
    (print-layout filled-layout)
    (time-to-print (deaugment-layout filled-layout))))


(deftest test-day9-1
  (let [_ (spit  "resources/mini.txt"
                 "F-7
|#|
L-J" :append false)]
    (is (= 50104 (day9-1 (io/resource "mini.txt"))))
    (is (= 1853455 (day9-1 (io/resource "test2.txt"))))
    (is (= 7968773085 (day9-1 (io/resource "input.txt"))) \))))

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

(defn neighbors [x y]
  (map (fn [[dx dy]] [(+ x dx) (+ y dy)]) (vals dir-offsets)))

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

(defn follow-loop
  "Walk the trace that passes through the cell at sx sy. Returns the number of cells in the closed
  loop it belongs to, or nil if the trace runs into a '.', a '#' or a neighbour that does not connect back."
  [layout sx sy]
  (let [start-dir (first (shape-dirs (get-grid layout sx sy)))]
    (loop [x sx
           y sy
           dir start-dir
           n 1]
      (let [[dx dy] (dir-offsets dir)
            next-x (+ x dx)
            next-y (+ y dy)
            next-dirs (shape-dirs (get-grid layout next-x next-y))]
        (cond
          (nil? next-dirs) nil
          (not (contains? next-dirs (opposite-dir dir))) nil
          (and (= next-x sx) (= next-y sy)) n
          :else (recur next-x next-y (first (disj next-dirs (opposite-dir dir))) (inc n)))))))

(defn dot-cells [layout]
  (for [y (range (count layout))
        x (range (count (first layout)))
        :when (= \. (get-grid layout x y))]
    [x y]))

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
  (let [total (count (remove #(= \# %) (apply concat layout)))]
    (when-let [[start _] (propagate layout (dot-cells layout))]
      (loop [stack [start]]
        (when-let [lay (peek stack)]
          (let [stack (pop stack)
                [x y shapes] (most-constrained-dot lay)]
            (if (nil? x)
              (let [[px py] (first (for [cy (range (count lay))
                                         cx (range (count (first lay)))
                                         :when (shape-dirs (get-grid lay cx cy))]
                                     [cx cy]))]
                (if (= total (follow-loop lay px py))
                  lay
                  (recur stack)))
              (recur (into stack (keep #(try-shape lay x y % total)) (reverse (sort shapes)))))))))))

(defn day9-2 [file]
  (let [aug (augmented-layout (read-layout file))
        solved (solve-loop aug)]
    (some-> solved deaugment-layout time-to-print)))

(deftest test-possible-shapes
  (let [between-f-and-7 (augmented-layout [[\F \. \7]])
        open-cell (augmented-layout [[\. \. \.] [\. \. \.] [\. \. \.]])]
    ;; F needs a trace to its right and 7 needs one to its left; the borders allow nothing vertical
    (is (= #{\-} (possible-shapes between-f-and-7 2 1)))
    ;; nothing constrains the centre, so every shape fits
    (is (= (set "-|F7LJ") (possible-shapes open-cell 2 2)))))

(deftest test-adjacency-map-rules
  ;; A side a trace connects through needs a neighbour that connects back ('.' is still unknown, '#' never
  ;; connects); a closed side needs a neighbour that does not connect back.
  (doseq [c (keys adjacency-map)
          side [:up :down :left :right]
          :let [back (opposite-dir side)
                connects-back? #(contains? (shape-dirs %) back)
                allowed (get-in adjacency-map [c side])]]
    (cond
      (= c \.) (is (= (set "-|F7LJ#.") allowed))
      (contains? (shape-dirs c) side) (is (= (conj (set (filter connects-back? (keys shape-dirs))) \.) allowed)
                                          (str c " " side))
      :else (is (= (into #{\. \#} (remove connects-back? (keys shape-dirs))) allowed)
                (str c " " side)))))

(deftest test-propagate
  (let [aug (augmented-layout (read-layout (io/resource "test2.txt")))]
    ;; propagation reaches the same fixed point as the row and column scans of Part One
    (is (= (scan-layout aug) (first (propagate aug (dot-cells aug)))))
    ;; two F's facing each other leave no shape that fits between them
    (is (nil? (propagate (augmented-layout [[\F \. \F]]) [[2 1]])))))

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
