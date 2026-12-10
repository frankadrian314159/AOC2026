(ns day2-test
  (:require [clojure.test :refer [deftest is]]
            [day2 :refer [day2-1 day2-2]]))


(deftest day2-test
  (is (= 16 (day2-1 "obbvb")))
  (is (= 11 (day2-1 "roygbv")))
  (is (= 30 (day2-1 "vbgyor")))
  (is (= 35 (day2-1 "vvvvvv")))
  (is (= 3564 (day2-1 (slurp "resources/day2-input.txt"))))
  (is (= 5713 (day2-2 (slurp "resources/day2-input.txt")))))