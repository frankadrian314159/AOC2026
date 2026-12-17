(ns day7
  (:require [clojure.java.io :as io]
            ;[clojure.math :as math]
            ;[clojure.math.combinatorics :as comb]
            ;[clojure.set :as set]
            ;[clojure.string :as s]
            [clojure.test :refer [deftest is]]
            [instaparse.core :as insta]))

(defn spy [label x] (println label x) x)

(def file-parser (insta/parser (io/resource "parse-file.ip")))

(defn third [x] (nth x 2))
(defn fourth [x] (nth x 3))

(defn add-scaled
  "Returns row + k*other, dropping terms that cancel to zero."
  [row k other]
  {:terms (reduce-kv (fn [terms v c]
                       (let [c' (+ (get terms v 0) (* k c))]
                         (if (zero? c') (dissoc terms v) (assoc terms v c'))))
                     (:terms row)
                     (:terms other))
   :const (mapv #(+ %1 (* k %2)) (:const row) (:const other))})

(def empty-row {:terms {} :const [0 0]})

(defn record->equation
  "Sum of (coefficient * location) over :terms equals :const."
  [{:keys [rel loc-name coords base-name loc-name1 loc-name2]}]
  (let [term (fn [row v c] (add-scaled row 1 {:terms {v c} :const [0 0]}))
        row  (term empty-row loc-name 1)]
    (case rel
      :at      (assoc row :const coords)
      :from    (assoc (term row base-name -1) :const coords)
      :between (-> row (term loc-name1 -1/2) (term loc-name2 -1/2)))))

(defn eliminate
  "Substitutes every already-solved variable out of row."
  [pivots row]
  (reduce (fn [r v]
            (if-let [p (pivots v)]
              (add-scaled r (- (get-in r [:terms v])) p)
              r))
          row
          (keys (:terms row))))

(defn add-equation [pivots equation]
  (let [{:keys [terms const] :as row} (eliminate pivots equation)]
    (if (empty? terms)
      (do (assert (every? zero? const) (str "Contradiction: " equation))
          pivots)                                   ; redundant equation
      (let [[v c] (first terms)
            row   (add-scaled empty-row (/ c) row)  ; coefficient of v is now 1
            back  (fn [ps k p]
                    (if-let [c (get-in p [:terms v])]
                      (assoc ps k (add-scaled p (- c) row))
                      ps))]
        (assoc (reduce-kv back pivots pivots) v row)))))

(defn solve
  "Map of name -> [x y] for every location the equations determine."
  [records]
  (let [pivots (reduce add-equation {} (map record->equation records))]
    (into {}
          (for [[v {:keys [terms const]}] pivots
                :when (= 1 (count terms))]
            [v const]))))

(defn parse-file [file]
  (->> file
       slurp;
       file-parser
       ;(spy "Locations: ")
       (map #(case (first %)
               :AtStmt {:rel :at :loc-name (second %) :coords [(parse-long (second (third %))) (parse-long (third (third %)))]}
               :FromStmt {:rel :from :loc-name (second %) :coords [(parse-long (second (third %))) (parse-long (third (third %)))] :base-name (fourth %)}
               :BetweenStmt {:rel :between :loc-name (second %) :loc-name1 (third %) :loc-name2 (fourth %)}))
       ))

;(parse-file (io/resource "test.txt"))

(defn day7 [file target]
  (let [eqns (parse-file file)
        ;_ (println loc-map)
        ]
    (get (solve eqns) target)))


(deftest test-day7-1-and-2
  (is (= [10185 13797] (day7 (io/resource "test.txt") "SHOVEL")))
  (is (= [17193 13857] (day7 (io/resource "input.txt") "SHOVEL")))
  (is (= [10066 19624] (day7 (io/resource "input.txt") "X")))
  )