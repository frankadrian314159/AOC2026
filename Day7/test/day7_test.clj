(ns day7-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [day7 :refer [parse-file]]
            [instaparse.core :as insta]))

(deftest test-parse-file
  (let [stmts (parse-file (io/resource "test.txt"))]
    (is (not (insta/failure? stmts)))
    (is (= 8 (count stmts)))
    (is (= {:rel :at :loc-name "A" :coords [10606 13707]}
           (first stmts)))
    (is (= {:rel :from :loc-name "B" :coords [17 -161] :base-name "A"}
           (second stmts)))
    (is (= {:rel :between :loc-name "D" :loc-name1 "E" :loc-name2 "B"}
           (last stmts)))))

(deftest test-parse-input
  (let [stmts (parse-file (io/resource "input.txt"))]
    (is (not (insta/failure? stmts)))
    (is (= 804 (count stmts)))))
