(ns day1
  (:require [clojure.string :as str]))

(defn day1 [filename comparison]
  (let [input (slurp filename)
        lines (str/split-lines input)
        numbers (map #(Integer/parseInt %) lines)]
    (->> numbers frequencies (sort-by val comparison) (take 3) (map first) (reduce *))))

(day1 "resources/day1-input.txt" >)
(day1 "resources/day1-input.txt" <)