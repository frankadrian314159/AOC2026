(ns day6-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [day6 :refer [expand-edges flip match-coords123 parse-file
                          parse-graph rotate]]))

(def square {1 [0 0], 2 [1 0], 3 [1 1], 2026 [0 1]})

(deftest parse-graph-keeps-only-edges-and-node-numbers
  (is (= [[:Edges "7" "8"]
          [:Edges "6" "9" "18"]]
         (parse-graph "7-8\r\n6-9,18\n"))))

(deftest expand-edges-makes-one-edge-per-target
  (is (= [[6 9] [6 8]]
         (expand-edges [:Edges "6" "9" "8"]))))

(deftest parse-file-reads-sample-input
  (let [edges (parse-file (io/resource "test.txt"))]
    (is (= 12 (count edges)))
    (is (= [7 8] (first edges)))
    (is (= [8 3] (last edges)))))

(deftest rotate-turns-the-grid-a-quarter-turn
  (is (= {1 [1 0], 2 [1 1], 3 [0 1], 2026 [0 0]} (rotate square)))
  (is (= square (-> square rotate rotate rotate rotate))))

(deftest flip-mirrors-the-grid
  (is (= {1 [0 1], 2 [1 1], 3 [1 0], 2026 [0 0]} (flip square)))
  (is (= square (flip (flip square)))))

(deftest match-coords123-shifts-light-2026-onto-the-target-grid
  (is (= [10 21] (match-coords123 [10 20] [11 20] [11 21] square)))
  (is (nil? (match-coords123 [10 20] [10 21] [11 21] square))))
