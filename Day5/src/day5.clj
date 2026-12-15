(ns day5
  (:require [clojure.math.combinatorics :as comb]
            [clojure.set :as set]
            [clojure.string :as s]
            [clojure.test :refer [deftest is]]
            [instaparse.core :as insta]))

(defn spy [label x] (println label x) x)

(def file-parser (insta/parser "resources/file-parser.ip"))
(def string-parser (insta/parser "resources/string-parser.ip"))

(defn append-to-accumulator [acc oprnds]
  ;(println "in append-to-accumulator - acc, oprnds: " acc oprnds)
  (let [num (first oprnds)
        ret (if (= acc "0") num (str acc num))]
    ;(println "in append-to-accumulator - num, ret; " num ret)
    ret))

(defn multiply-accumulator [acc oprnds]
  ;(println "in multiply-accumulator - acc, oprnds: " acc oprnds)
  (let [acc-num (parse-long acc)
        op (first oprnds)]
    (str (* acc-num op))))

(defn divide-accumulator [acc oprnds]
  ;(println "in divide-accumulator - acc, oprnds: " acc oprnds)
  (let [acc-num (parse-long acc)
        op (first oprnds)]
    (str (quot acc-num op))))

(defn replace-digits [acc oprnds]
  ;(println "in replace-digits - acc, oprnds: " acc oprnds)
  (let [op1 (first oprnds)
        op2 (second oprnds)]
    (s/replace acc op1 op2)))

(defn oct [acc _op]
  (-> acc parse-long (Long/toString 8)))

(defn bksp [acc _op]
  ;(println "in bksp - acc: " acc)
  (if (= 1 (count acc))
    "0"
    (subs acc 0 (dec (count acc)))))

(deftest test-bksp
  (is (= "0" (bksp "0" true)))
  (is (= "0" (bksp "2" true)))
  (is (= "1" (bksp "12" true)))
  (is (= "99" (bksp "998" true))))

(defn third [coll] (nth coll 2))

(defn tree-parser [parse-tree]
  (->> parse-tree
       (drop 1)
       (map #(case (first %)
               :Number {:op append-to-accumulator :oprnds [(second %)]}
               :Mult {:op multiply-accumulator :oprnds [(parse-long (->> % second second))]}
               :Div {:op divide-accumulator :oprnds [(parse-long (->> % second second))]}
               :Replace {:op replace-digits :oprnds [(->> % second second) (->> % third second)]}
               :Oct {:op oct :oprnds []}
               :Bksp {:op bksp :oprnds []}))))

(defn parse-buttons [filename]
  (->> filename
       slurp
       file-parser
       tree-parser))

(deftest test-parse-buttons
  (is (= [:File [:Number "9"] [:Mult [:Number "9"]] [:Div [:Number "2"]] [:Replace [:Number "1"] [:Number "9"]] [:Oct] [:Bksp]]
         (parse-buttons "resources/test1.txt")))
  (is (= [:File [:Number "9"] [:Number "3"] [:Replace [:Number "0"] [:Number "4"]] [:Div [:Number "3"]] [:Mult [:Number "6"]]
          [:Bksp] [:Mult [:Number "9"]] [:Oct] [:Replace [:Number "1"] [:Number "9"]]]
         (parse-buttons "resources/input.txt"))))


(defn do-op [acc op]
  ;(println "in do-op - acc, op: " acc, op)
  ((:op op) acc (:oprnds op)))

(defn do-ops [ops]
  ;(println "in do-ops - ops: " ops)
  (reduce (fn [acc op] (do-op acc op)) "0" ops))

(defn day5-1 [filename]
  (let [buttons (parse-buttons filename)
        ;_ (println "buttons: " buttons)
        op-combos (concat
                   (comb/cartesian-product buttons buttons buttons)
                   (comb/cartesian-product buttons buttons)
                   (mapv list buttons))
        ;_ (println "op-combos: " op-combos)
        ]
    (->> op-combos
         (mapv do-ops)
         ;(spy "do-ops: ")
         distinct
         ;(spy "distinct: ")
         (mapv parse-long)
         ;(spy "pl: ")
         (reduce +))))

(defn limit-4 [acc button-press-result]
  ;(println "in limit-4 - acc, button-press-result: " acc button-press-result)
  (if (> (count button-press-result) 4) acc button-press-result))

(defn press-button [acc op]
  ;(println "in press-button - acc, op: " acc op)
  (let [ret (parse-long (limit-4 (str acc) ((:op op) (str acc) (:oprnds op))))
        ;_ (println "in press-button - ret: " ret)
        ]
    ret))

(defn day5-2 [filename display-registry frontier-nodes]
  (let [buttons (parse-buttons filename)]
        ;(println "buttons: " buttons)
    (loop
     [frontier (rest frontier-nodes)
      node (first frontier-nodes)
      registry display-registry
      ct 0]
      (let [button-press-results (set (map #(press-button node %) buttons))
            next-registry (set (conj (set registry) node))
            new-nodes (remove next-registry button-press-results)
            next-frontier (set (concat frontier new-nodes))
            [next-node rest-nodes] [(first next-frontier) (rest next-frontier)]
            _ (when (= 0 (mod ct 100)) (spit "resources/loop.log" (str ct " in day5-2 - button-press-results, registry length, frontier length: " (pr-str button-press-results) " " (pr-str (count next-registry)) " " (pr-str (count next-frontier)) "\n") :append true))]
        (if next-node (recur rest-nodes next-node next-registry (inc ct)) (reduce + next-registry))))))

(deftest test-day5-1-and-2
  ;(is (= "1" (do-ops (tree-parser (string-parser (first '("[9][oct][bksp]")))))))
  ;(is (= "2" (do-ops (tree-parser (string-parser (first '("[9][/2][/2]")))))))
  ;(is (= "4" (do-ops (tree-parser (string-parser (first '("[9][/2]")))))))
  ;(is (= "5" (do-ops (tree-parser (string-parser (first '("[9][oct][/2]")))))))
  ;(is (= "8" (do-ops (tree-parser (string-parser (first '("[9][*9][bksp]")))))))
  ;(is (= "9" (do-ops (tree-parser (string-parser (first '("[9]")))))))
  ;(is (= "11" (do-ops (tree-parser (string-parser (first '("[9][oct]")))))))
  ;(is (= "13" (do-ops (tree-parser (string-parser (first '("[9][oct][oct]")))))))
  ;(is (= "36" (do-ops (tree-parser (string-parser (first '("[9][/2][*9]")))))))
  ;(is (= "40" (do-ops (tree-parser (string-parser (first '("[9][*9][/2]")))))))
  ;(is (= "49" (do-ops (tree-parser (string-parser (first '("[9][9][/2]")))))))
  ;(is (= "81" (do-ops (tree-parser (string-parser (first '("[9][*9]")))))))
  ;(is (= "89" (do-ops (tree-parser (string-parser (first '("[9][*9][1->9]")))))))`
  ;(is (= "99" (do-ops (tree-parser (string-parser (first '("[9][9]")))))))
  ;(is (= "119" (do-ops (tree-parser (string-parser (first '("[9][oct][9]")))))))
  ;(is (= "121" (do-ops (tree-parser (string-parser (first '("[9][*9][oct]")))))))
  ;(is (= "143" (do-ops (tree-parser (string-parser (first '("[9][9][oct]")))))))
  ;(is (= "729" (do-ops (tree-parser (string-parser (first '("[9][*9][*9]")))))))
  ;(is (= "819" (do-ops (tree-parser (string-parser (first '("[9][*9][9]")))))))
  ;(is (= "891" (do-ops (tree-parser (string-parser (first '("[9][9][*9]")))))))
  ;(is (= "999" (do-ops (tree-parser (string-parser (first '("[9][9][9]")))))))
  ;(is (= 21505 (day5-1 "resources/input.txt")))
  ;(is (= 9 (press-button (str 0) {:op append-to-accumulator, :oprnds ["9"]})))
  ;(is (= 35332647 (day5-2 "resources/test1.txt" #{0} '(0))))
  (is (= 39105514 (day5-2 "resources/input.txt" #{0} '(0))))
  )