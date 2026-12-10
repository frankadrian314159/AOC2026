(ns day3-test
  (:require [clojure.string :as s]
            [clojure.test :refer [deftest is]]
            [day3 :refer [day3-1 grid-get has-tree check-square squares-in-line
                          tree-locs get-grid day3-2 pts-sw get-bounds in-square
                          find-square count-squares]]))


(deftest grid-get-test
  (let [grid (->> "resources/test1.txt" slurp s/split-lines (map vec))]
    (is (= \# (grid-get grid 0 0)))
    (is (= \. (grid-get grid 1 0)))
    (is (= \# (grid-get grid 4 0)))
    (is (= \. (grid-get grid 3 0)))
    (is (= \# (grid-get grid 0 4)))
    (is (= \# (grid-get grid 4 4)))
    (is (= \. (grid-get grid 2 3)))))

(deftest has-tree-test
  (let [grid (->> "resources/test1.txt" slurp s/split-lines (map vec))]
    (is (= true (has-tree grid 0 0)))
    (is (= false (has-tree grid 1 0)))
    (is (= true (has-tree grid 4 0)))
    (is (= false (has-tree grid 3 0)))
    (is (= true (has-tree grid 0 4)))
    (is (= true (has-tree grid 4 4)))
    (is (= false (has-tree grid 2 3)))))

(deftest check-square-test
  (let [grid (->> "resources/test1.txt" slurp s/split-lines (map vec))]
    (is (= true (check-square grid 0 0 4)))
    (is (= false (check-square grid 0 1 4)))
    (is (= false (check-square grid 0 0 3)))
    (is (= false (check-square grid 1 0 4)))
    (is (= false (check-square grid 0 2 4)))
    (is (= false (check-square grid 0 0 2)))))

(deftest squares-in-line-test
  (let [grid (->> "resources/test1.txt" slurp s/split-lines (map vec))]
    (is (= 1 (squares-in-line grid 0)))
    (is (= 0 (squares-in-line grid 1)))
    (is (= 0 (squares-in-line grid 2)))
    (is (= 0 (squares-in-line grid 3)))
    (is (= 0 (squares-in-line grid 4)))))

(deftest day3-test
  ;(is (= 1 (day3-1 "resources/test1.txt")))
  ;(is (= 1 (day3-1 "resources/test2.txt")))
  ;(is (= 1 (day3-1 "resources/test3.txt")))
  ;(is (= 1 (day3-1 "resources/test4.txt")))
  ;(is (= 2 (day3-1 "resources/test5.txt")))
  ;(is (= 2 (day3-1 "resources/test6.txt")))
  ;(is (= 2 (day3-1 "resources/test7.txt")))
  ;(is (= 2 (day3-1 "resources/test8.txt")))
  ;(is (= 5 (day3-1 "resources/test9.txt")))
  ;(is (= 30 (day3-1 "resources/test10.txt")))
  ;(is (= 294 (day3-1 (slurp "resources/day3-1-input.txt"))))
  ;(is (= 1317 (day3-2 "resources/day3-1-input.txt.txt")))
  )

(deftest get-grid-and-tree-locs
  ;(is (= 4 (count (tree-locs (get-grid "resources/test11.txt")))))
  ;(is (= '((0 3) (1 0) (3 4) (4 1)) (tree-locs (get-grid "resources/test12.txt"))))
  ;(is (= '((3 4) (4 1)) (pts-sw '(1 0) (tree-locs (get-grid "resources/test12.txt")))))
  ;(is (= '[0 4 0 4] (get-bounds (tree-locs (get-grid "resources/test12.txt")))))
  ;(is (in-square (get-grid "resources/test12.txt") '(1 0) '(0 3) '(3 4) '(4 1)))
  ;(is (= '((0 2) (1 1) (1 2) (1 3) (1 4) (2 0) (2 1) (2 4) (3 0) (3 2) (3 3) (4 0) (4 1) (4 2) (4 4)) (pts-sw '(0 0) (tree-locs (get-grid "resources/test17.txt")))))
  ;(is (= 0 (let [grid (get-grid "resources/test12.txt")] (count-squares grid (tree-locs grid) '(1 1)))))
  ;(is (= 1 (day3-2 "resources/test11.txt")))
  ;(is (= 1 (day3-2 "resources/test12.txt")))
  ;(is (= 1 (day3-2 "resources/test13.txt")))
  ;(is (= 1 (day3-2 "resources/test14.txt")))
  ;(is (= 6 (day3-2 "resources/test15.txt")))
  ;(is (= 6 (day3-2 "resources/test16.txt")))
  ;(is (= 5 (day3-2 "resources/test17.txt")))
  ;(is (= 196 (day3-2 "resources/test18.txt")))
  (is (= 1317 (day3-2 "resources/day3-1-input.txt")))
  )

