(ns day1-test
  (:require [clojure.test :refer [deftest is]]
            [day1 :refer [day1]]))


(deftest day1-test 
  (is (= 186276 (day1 "resources/test.txt" >)))
  (is (= 193050 (day1 "resources/test.txt" <))))