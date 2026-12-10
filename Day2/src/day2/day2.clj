(ns day2
  (:require [clojure.string :as s]))

(defn day2-1 [input]
  (let [ROAD (apply str (take (count input) (repeat "roygbv")))
        _ (println "ROAD: " ROAD)]
    (reduce
     (fn [acc c]
       (let [_ (println "acc: " acc "c: " (str c))
             new-acc (s/index-of ROAD c (inc acc))
             _ (print " new-acc: " new-acc)]
         new-acc))
     0
     input)))

;(day2-1 (slurp "resources/day2-input.txt"))

(defn  rearrange-input [input]
  (apply str
         (apply str (take (count (filter #(= \r %) input)) (repeat \r)))
         (apply str (take (count (filter #(= \v %) input)) (repeat \v)))
         (apply str (take (count (filter #(= \b %) input)) (repeat \b)))
         (apply str (take (count (filter #(= \g %) input)) (repeat \g)))
         (apply str (take (count (filter #(= \y %) input)) (repeat \y)))
         (apply str (take (count (filter #(= \o %) input)) (repeat \o)))))

(defn day2-2 [input]
  (let [ROAD (apply str (take (count input) (repeat "roygbv"))) 
        _ (println "ROAD: " ROAD)]
    (reduce
     (fn [acc c]
       (let [_ (println "acc: " acc "c: " (str c))
             new-acc (s/index-of ROAD c (inc acc))
             _ (print " new-acc: " new-acc)]
         new-acc))
     0
     (rearrange-input input))))

;(day2-2 (slurp "resources/day2-input.txt"))