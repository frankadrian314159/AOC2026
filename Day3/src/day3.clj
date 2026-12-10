(ns day3
  (:require [clojure.string :as s]
  [clojure.math.combinatorics :refer [cartesian-product]]))

(defn grid-get [grid x y]
  (if (or (>= y (count grid)) (< y 0) (>= x (count (first grid))) (< x 0))
    \.
    (let [line (nth grid y)]
      (nth line x))))

(defn has-tree [grid x y]
  (let [obj (grid-get grid x y)]
    (= obj \#)))

(defn check-square [grid line-num nw ne]
  (let [size (- ne nw)
        has-nw (has-tree grid nw line-num)
        has-ne (has-tree grid ne line-num)
        has-sw (has-tree grid nw (+ size line-num))
        has-se (has-tree grid ne (+ size line-num))]
    (and has-nw has-ne has-sw has-se)))

(defn squares-in-line [grid line-num]
  (loop [nw 0
         total 0]
    (if (>= nw (count (first grid)))
      total
      (recur (inc nw)
             (+ total
                (loop [ne (inc nw)
                       line-total 0]
                  (if (>= ne (count (first grid)))
                    line-total
                    (recur (inc ne)
                           (+ line-total
                              (if (check-square grid line-num nw ne)
                                1
                                0))))))))))

(defn day3-1 [filename]
  (let [grid (->> filename slurp s/split-lines (map vec))
        h (count grid)]
    (reduce + (map #(squares-in-line grid %) (range h)))))


;(day3-1 "resources/test1.txt")
;(day3-1 "resources/day3-1-input.txt")

(defn ptx [pt] (first pt))
(defn pty [pt] (second pt))

(defn sw-of [p1 p2] (and (>= (pty p2) (pty p1)) (> (ptx p2) (ptx p1)) (not (= p1 p2))))

(defn get-grid [filename]
  (->> filename slurp s/split-lines (map vec)))

(defn tree-locs [grid] 
  (let [h (count grid)
        w (count (first grid))
        places (cartesian-product (range w) (range h))
        locs (filter #(has-tree grid (ptx %) (pty %)) places)]
    locs))

(defn get-bounds [locs] [(apply min (map ptx locs)) (apply max (map ptx locs)) (apply min (map pty locs)) (apply max (map pty locs))])

(defn in-bounds [p bounds] (and (<= (first bounds) (ptx p) (second bounds)) (<= (nth bounds 2) (pty p) (nth bounds 3))))
  
(defn pts-sw [p1 locs] (filter #(sw-of p1 %) locs))

(defn in-square [grid p1 p2 p3 p4] (let [found-square (and (has-tree grid (ptx p1) (pty p1))
                                                           (has-tree grid (ptx p2) (pty p2))
                                                           (has-tree grid (ptx p3) (pty p3))
                                                           (has-tree grid (ptx p4) (pty p4)))]
                                     (when found-square [p1 p2 p3 p4])))

(defn find-square [grid locs p1 p2]
  (let [bounds (get-bounds locs) 
        dx (- (ptx p2) (ptx p1))
        dy (- (pty p2) (pty p1))
        da (if (= dx 0) dy (if (= dy 0) dx nil)) 
        p3 (if (= dx 0) [(ptx p2) (+ (pty p2) da)]  [(- (ptx p2) dy) (+ (pty p2) dx)]) 
        p4 (if (= dy 0) [(- (ptx p3) da) (pty p3)] [(- (ptx p3) dx) (- (pty p3) dy)]) 
        p3-in-bounds (in-bounds p3 bounds)
        p4-in-bounds (in-bounds p4 bounds)
        pv1 (into [] p1)
        pv2 (into [] p2)
        points-in-square (in-square grid pv1 pv2 p3 p4) 
        ]
    (when (and p3-in-bounds p4-in-bounds points-in-square) points-in-square)))

(defn count-squares
  ([grid locs p]
   (let [sw-pts (pts-sw p locs) 
         ct (count (filter #(not (= nil %)) (map #(find-square grid locs p %) sw-pts))) 
         ]
     ct))
  ([grid locs pts _]
   (reduce + (map  #(count-squares grid locs %) pts))))
  

  (defn day3-2 [filename] 
    (let [grid (get-grid filename)
          locs (tree-locs grid)]
      (count-squares grid locs locs true)))

;(day3-2 "resources/day3-1-input.txt")