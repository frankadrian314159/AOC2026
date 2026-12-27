;; Archived from src/day9.clj: the segment-tracing and A*-routing approach to Part Two.
;; Replaced by the constraint-propagation + backtracking search. Not on the classpath.
;; Needs: day9's augmented-layout, get-grid, adjacency-map, deaugment-layout, time-to-print,
;; and clojure.math.combinatorics (as comb).

(defn map-item [ksel v kval coll]
  ;(println "in map-item - ksel, v, kval: " ksel v kval)
  (let [elems (filter #(= v (ksel %)) coll)
        _ (assert (= 1 (count elems)))]
    (kval (first elems))))

(def start-dirs
  [{:char \. :dirs #{}}
   {:char \# :dirs #{}}
   {:char \- :dirs #{:left :right}}
   {:char \| :dirs #{:up :down}}
   {:char \F :dirs #{:right :down}}
   {:char \7 :dirs #{:left :down}}
   {:char \L :dirs #{:right :up}}
   {:char \J :dirs #{:left :up}}])

(def continuation
  [{:dir nil :traces [] :next-dir []}
   {:dir :left :traces [\- \F \L] :next-dir [:left :down :up]}
   {:dir :right :traces [\- \7 \J]  :next-dir [:right :down :up]}
   {:dir :up :traces [\| \F \7] :next-dir [:up :right :left]}
   {:dir :down :traces [\| \J \L] :next-dir [:down :left :right]}])

(defn next-coords [dir [x y]]
  ;(println "in next-coords - dir [x y]: " dir "[" x " " y "]")
  (map-item :dir dir :next-coords
            [{:dir nil :next-coords [nil nil]}
             {:dir :up :next-coords [x (dec y)]}
             {:dir :down :next-coords [x (inc y)]}
             {:dir :left :next-coords [(dec x) y]}
             {:dir :right :next-coords [(inc x) y]}]))


(defn get-continuation [layout dir [x y]]
  ;(println "in get-continuation - dir, [x y]: " dir "[" x " " y "]") 
  (let [traces (map-item :dir dir :traces continuation)
        next-dirs (map-item :dir dir :next-dir continuation)
        [next-x next-y] (next-coords dir [x y])
        next-dir (get (zipmap traces next-dirs) (get-grid layout next-x next-y))]
    (if next-dir
      [next-dir [next-x next-y]]
      [nil nil])))

(defn trace-segment
  ([layout interior-nodes dir [x y]]
     ;(println "in trace-segment - interior-nodes dir [x y]: " interior-nodes dir "[" x " " y "]")
   (let [next-interior-nodes (conj interior-nodes [x y])
         [next-dir [next-x next-y]] (get-continuation layout dir [x y])]
     (if (or (not next-dir) (contains? next-interior-nodes [next-x next-y]))
       [next-interior-nodes [[x y] dir]]
       (trace-segment layout next-interior-nodes next-dir [next-x next-y]))))
  ([layout [x y]]
     ;(println "in trace-segment - char: " (get-grid layout x y))
     ;(println "in trace-segment -  [x y]: " "[" x " " y "]")
   (let [dirs (map-item :char (get-grid layout x y) :dirs start-dirs)
         [i-nodes-d1 [[end-x-d1 end-y-d1] end-dir-d1]]
         (trace-segment layout #{} (first dirs) [x y])
         [i-nodes-d2 [[end-x-d2 end-y-d2] end-dir-d2]]
         (trace-segment layout #{} (second dirs) [x y])]
     [(set (concat i-nodes-d1 i-nodes-d2))
      (hash-set [[end-x-d1 end-y-d1] end-dir-d1] [[end-x-d2 end-y-d2] end-dir-d2])])))

(deftest test-trace-segment
  (let [chain (augmented-layout [[\F \- \7 \.] [\. \. \J \.]])
        closed-loop (augmented-layout [[\F \- \7] [\| \# \|] [\L \- \J]])
        expected-chain [#{[1 1] [2 1] [3 1] [3 2]}
                        #{[[3 2] :left] [[1 1] :down]}]]
    ;; an open chain is followed around its bends, from any cell on it
    (is (= expected-chain (trace-segment chain [1 1])))
    (is (= expected-chain (trace-segment chain [2 1])))
    (is (= expected-chain (trace-segment chain [3 2])))
    ;; a closed loop terminates and visits every pipe cell exactly once
    (is (= #{[1 1] [2 1] [3 1] [3 2] [3 3] [2 3] [1 3] [1 2]}
           (first (trace-segment closed-loop [1 1]))))))

(defn find-layout-segments [layout]
  (doall (distinct (filter #(seq (second (second %)))
                           (for [y (range (count layout))
                                 x (range (count (first layout)))]
                             (trace-segment layout [x y]))))))

(defn ends [seg] (map first (second seg)))
(defn dirs [seg] (map second (second seg)))

(defn manhattan-distance [[c1x c1y] [c2x c2y]] (+ (abs (- c1x c2x)) (abs (- c1y c2y))))

(defn calculate-score [segs]
  (let [cs1 (ends (key segs))
        cs2 (ends (val segs))]
    (->> (comb/cartesian-product cs1 cs2)
         ;(spy "in calculate-score - cs1 cs2: ")
         (map #(apply manhattan-distance %))
         (sort <)
         ;(spy "in calculate-score - sorted scores: ")
         first)))

(defn score [p] (->> (zipmap p (rest (cycle p)))
                     (map calculate-score)
                     ;(spy "in calculate-score - score: ")
                     (reduce + 0)))

(defn put-grid [layout [[x y] trace _]]
  (assoc-in layout [y x] trace))

(defn apply-path [layout path]
  (reduce put-grid layout path))

(defn gen-neighbors [layout dir [x y]] 
  (let [traces (map-item :dir dir :traces continuation)
        next-dirs (map-item :dir dir :next-dir continuation)
        [next-x next-y] (next-coords dir [x y])
        ;_ (println "in gen-neighbors - traces next-dirs next-x next-y: "  traces next-dirs next-x next-y)
        next-traces (map (fn [[t nd]] (if (= \. (get-grid layout next-x next-y)) [[next-x next-y] t nd] nil)) (zipmap traces next-dirs))
        nexts (filter #(not (= nil %)) next-traces)]
    nexts))

(def opposite-dir {:up :down :down :up :left :right :right :left})

(defn route-points [layout [[x1 y1] d1] [[x2 y2] d2]]
  ;(println "in route-points - p1 d1 p2 d2: " "[" x1 y1 "]" d1 "[" x2 y2 "]" d2)
  (let [initial-queue-entry [[x1 y1] [] d1 (manhattan-distance [x1 y1] [x2 y2])]
        ;_ (println "initial-queue-entry: " initial-queue-entry)
        ]
    (loop [queue  [initial-queue-entry]
           [[x y] traces dir _] (first queue)
           visited #{[x1 y1 d1]}]
      (cond
        ;; queue exhausted: there is no route
        (nil? x) nil
        ;; the next step from here lands on the target end, and the target is open towards us
        (let [[_ next-pos] (get-continuation layout dir [x y])]
          (and (= next-pos [x2 y2]) (= (opposite-dir dir) d2)))
        (apply-path layout traces)
        :else
        (let [next-candidates (->> (gen-neighbors layout dir [x y])
                                   ;; never revisit a state, and never cross the path being built
                                   (remove (fn [[[next-x next-y] _ new-dir]]
                                             (or (contains? visited [next-x next-y new-dir])
                                                 (some #(= [next-x next-y] (first %)) traces))))
                                   (map (fn [[[next-x next-y] trace new-dir]]
                                          [[next-x next-y] (conj traces [[next-x next-y] trace]) new-dir (manhattan-distance [next-x next-y] [x2 y2])])))
              ;_ (println "next-candidates: " next-candidates)
              next-queue (sort-by fourth < (concat (rest queue) next-candidates))
              ;_ (println "next-queue: " next-queue)
              ]
          (recur next-queue
                 (first next-queue)
                 (into visited (map (fn [[[cx cy] _ cd]] [cx cy cd]) next-candidates))))))))

(deftest test-route-points
  (let [open-row (augmented-layout [[\F \. \. \7]])
        blocked-row (augmented-layout [[\F \# \# \7]])
        touching (augmented-layout [[\F \7]])]
    ;; two open ends facing each other are joined by straight pipe
    (is (= [\# \F \- \- \7 \#] (nth (route-points open-row [[1 1] :right] [[4 1] :left]) 1)))
    ;; the ends already touch, so nothing needs to be placed
    (is (= touching (route-points touching [[1 1] :right] [[2 1] :left])))
    ;; no empty cell to route through: the search ends with nil instead of running forever
    (is (nil? (route-points blocked-row [[1 1] :right] [[4 1] :left])))))

(defn pick-points-to-route [layout segs]
  (let [;_ (println "in pick-points-to-route - segs: " segs)
        cs1 (ends (key segs))
        d1 (dirs (key segs))
        cs2 (ends (val segs))
        d2 (dirs (val segs))
        ;_ (println "in pick-points-to-route - cs1 d1 cs2 d2: " [cs1] d1 [cs2] d2)
        possible-points-to-route
        (comb/cartesian-product [[(first cs1) (first d1)] [(second cs1) (second d1)]] [[(first cs2) (first d2)] [(second cs2) (second d2)]])
        ;_ (println "in pick-points-to-route - possible-points-to-route: " possible-points-to-route)
        endpoints-with-scores (map (fn [[[e1 d1] [e2 d2]]] {:es [[e1 d1] [e2 d2]] :score (manhattan-distance e1 e2)}) possible-points-to-route)
        ;_ (println "in pick-points-to-route - endpoints-with-scores: " endpoints-with-scores)
        endpoints-to-route (first (sort-by :score < endpoints-with-scores))
        ;_ (println "in pick-points-to-route - endpoints-to-route: " endpoints-to-route)
        ]
    (route-points layout (first (:es endpoints-to-route)) (second (:es endpoints-to-route)))))

(defn route [layout segments]
  ;(println "in route - segments: " segments)
  ;find which points to connect
  (let [segs-to-route (zipmap segments (rest (cycle segments)))
        ;_ (println "in route - segs-to-route: " segs-to-route)
        ]
    ;; thread the layout through every connection so later routes see the pipe already placed;
    ;; a connection with no route makes the whole route nil
    (reduce (fn [routed-layout segs]
              (if-let [new-layout (pick-points-to-route routed-layout segs)]
                new-layout
                (reduced nil)))
            layout
            segs-to-route)))

(deftest test-route
  (let [layout (augmented-layout [[\F \- \- \.]
                                  [\. \. \. \|]
                                  [\. \. \. \|]
                                  [\. \. \. \|]
                                  [\L \- \. \.]])
        segments (mapv #(trace-segment layout %) [[1 1] [4 3] [1 5]])
        expected (augmented-layout [[\F \- \- \7]
                                    [\| \. \. \|]
                                    [\| \. \. \|]
                                    [\| \. \. \|]
                                    [\L \- \- \J]])]
    ;; three open segments are joined into one ring, each route seeing the previous ones
    (is (= expected (route layout segments)))))

(defn join-segments [layout segments]
  (->> segments
       comb/permutations
       ;(spy "in join-segments - permutations: ")
       (map (fn [x] {:perm x :score (score x)}))
       (sort-by :score)
       ;(spy "in join-segments - score-sorted permutations: ")
       (first)
       ;(spy "in join-segments - lowest score permutation: ")
       (:perm)
       ;(spy "in join-segments - permutation: ")
       (route layout)))

(defn day9-2 [file]
  (let [aug (augmented-layout (read-layout file))
        deduced-layout (scan-layout aug)
        ;_ (print-layout deduced-layout)
        ;_ (println (get-grid deduced-layout 0 0))
        ;_ (println (get-grid deduced-layout 1 1))
        layout-segments (find-layout-segments deduced-layout)
        ;_ (spy "in day9-2 - layout-segments: " layout-segments)
        routed-layout (join-segments deduced-layout layout-segments)]
    (time-to-print (deaugment-layout routed-layout))))

(deftest test-day9-2
  (is (= nil (day9-2 (io/resource "test1.txt")))))