(ns day8
  (:require [clojure.java.io :as io]
            [clojure.math :as math]
            [clojure.math.combinatorics :as comb]
            ;[clojure.set :as set]
            [clojure.string :as s]
            [clojure.test :refer [deftest is]]
            ;[instaparse.core :as insta]
            ))

(defn spy [label x] (println label x) x)

(defn third [x] (nth x 2))
(defn fourth [x] (nth x 3))

(defn parse-file [file]
  (->> file
       slurp
       s/split-lines
       (map #(s/split % #": "))
       (spy "params: " )))

(defn find-param [params param-name]
  (second (first (filter #(= param-name (first %)) params))))

(defn password [seed start len]
  (let [extension-length (+ start len)]
    (first
     (first
      (filter #(> (count (first %)) extension-length)
              (iterate (fn [x] [(str (first x) (apply str (reverse (subs (first x) (dec (second x)) (dec (* 2 (second x))))))) (inc (second x))])
                        [seed 1]))))))

(defn day8-1 [file augment]
 (let [params (parse-file file)
       seed (find-param params "Seed")
       start (+ (parse-long (find-param params "Password start")) augment)
       len (parse-long (find-param params "Password length"))]
   (subs (password seed start len) (dec start) (dec (+ start len)))))
;;=> The REPL session closed before the evaluation finished

(defn gen [seed n] (loop [s seed k 1] (if (> k n) s (recur (str s (apply str (reverse (subs s (dec k) (dec (* 2 k)))))) (inc k)))))

(defn char-at
  "Character at 0-based `position` of the infinite string.

  The string is the seed followed by blocks. Block number n (n = 1, 2, ...)
  is the reverse of the n characters of the string that start at index n-1.
  Every position past the seed lies inside some block, and its character is a
  copy of an earlier position, so we keep jumping to that earlier position
  until we land inside the seed."
  [seed position]
  (let [seed-length (count seed)
        ;; Length of the string after blocks 1..block-number have been appended.
        length-after (fn [block-number]
                       (+ seed-length (/ (* block-number (inc block-number)) 2)))
        ;; The block holding `target`, i.e. the n where
        ;; length-after(n-1) <= target < length-after(n).
        block-containing (fn [target]
                           ;; Start from an estimate, then adjust up or down.
                           (loop [block-number (bigint (Math/sqrt (* 2 (- target seed-length))))]
                             (cond (< target (length-after (dec block-number))) (recur (dec block-number))
                                   (>= target (length-after block-number)) (recur (inc block-number))
                                   :else block-number)))]
    (loop [position (bigint position)]
      (if (< position seed-length)
        (nth seed (int position))
        (let [block-number (block-containing position)
              offset-in-block (- position (length-after (dec block-number)))
              ;; The block is the reversed run of characters from index
              ;; block-number-1 to 2*block-number-2, so offset 0 is the
              ;; run's last character.
              source-position (- (* 2 block-number) 2 offset-in-block)]
          (recur source-position))))))

(defn window [seed start len] (apply str (for [i (range len)] (char-at seed (+ (dec start) i)))))

(defn day8-2 [file augment]
  (let [params (parse-file file)
        seed (find-param params "Seed")
        start (+ (parse-long (find-param params "Password start")) augment)
        len (parse-long (find-param params "Password length"))]
    (window seed start len)))

(deftest test-char-at-matches-generated-string
  (let [seed "abcde"
        generated (gen seed 60)]
    (is (= (subs generated 0 1000) (apply str (map #(char-at seed %) (range 1000)))))))

(deftest test-day8-1-and-2
  (is (= "dceacbed" (day8-1 (io/resource "test.txt") 0)))
  (is (= "fqphvmkbmfbhvmfq" (day8-1 (io/resource "input.txt") 0)))
  (is (= "edebcaac" (day8-2 (io/resource "test.txt") 100000000000000N)))
  (is (= "mkbqphhbfmkbqpmv" (day8-2 (io/resource "input.txt") 100000000000000N))))