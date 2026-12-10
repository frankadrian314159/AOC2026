(ns day4
  (:require [clojure.string :as s]
            [clojure.test :refer [deftest is]]))

(defn spy [label x] (println label x) x)

(defn random-sel [seq]
  (nth seq (rand (count seq))))

(deftest test-random-sel
  (let [seq  "roygbv"
        set-seq (into #{} seq)]
    (is (reduce #(and %1 %2) (take 10 (repeatedly #(set-seq (random-sel seq))))))))

(defn bc-length [bc] (count bc))

(deftest test-bc-length
  (is (= 1 (bc-length "b")))
  (is (= 2 (bc-length "b?")))
  (is (= 3 (bc-length "b?v"))))

(def wildcard \?)

(defn match-char [a b]
  (let [out (if (= a wildcard) b (if (= b wildcard) a (when (= a b) b)))]
    out))

(deftest test-match-char
  (is (= \b (match-char \? \b)))
  (is (= \a (match-char \a \?)))
  (is (= \a (match-char \a \a)))
  (is (= nil (match-char \a \b))))

(defn merge-chunks [pat n]
  (->> (partition-all n pat)
       (reduce (fn [acc chunk]
                 (mapv match-char
                      acc
                      (concat chunk (repeat \?)))))))

(defn check-pat [pat n]
  (let [resolved (merge-chunks pat n)]
    (when (every? some? resolved)
      (apply str resolved))))

(defn match-pat [a]
  (->> (range 1 (inc (bc-length a)))
       (keep #(check-pat a %))
       first))

(deftest test-match-pat
  (is (= "rgb" (match-pat "rgbrgbrgb")))
  (is (= "vr" (match-pat "?rv")))
  (is (= "o?yv?"  (match-pat "o??v???y")))
  (is (= "?vbg" (match-pat "??bg?v??")))
  (is (= "b" (match-pat "??b?????")))
  (is (= "?" (match-pat "???"))))



(defn find-min-instructions [label]
  (->
   (->> label
        (spy "label: ")
        match-pat
        (spy "match-pat: "))
   (s/replace \? (random-sel "roygbv"))))

(deftest test-find-min-instructions
  (is (= 3 (count (find-min-instructions "rgbrgbrgb"))))
  (is (= 2 (count (find-min-instructions "?rv"))))
  (is (= 5 (count (find-min-instructions "o??v???y"))))
  (is (= 4 (count (find-min-instructions "??bg?v??"))))
  (is (= 1 (count (find-min-instructions "??b?????"))))
  (is (= 1 (count (find-min-instructions "???")))))

(defn day4-1 [filename]
  (->> filename
       slurp
       s/split-lines
       (map find-min-instructions)
       (map bc-length)
       (reduce +)))

(deftest test-day4-1
  (is (= 16 (day4-1 "resources/test1.txt")))
  (is (= 8135 (day4-1 "resources/input.txt")))
  )

(defn day4-2 [filename]
  (->> filename
       slurp
       s/split-lines
       (partition-all 20)
       (map #(apply str %))
       (apply str)
       (spy "concat: ")
       find-min-instructions
       bc-length
       ))

(deftest test-day4-1
  (is (= 16 (day4-2 "resources/test2.txt")))
  (is (= 1 (day4-2 "resources/input.txt")))
  )
  