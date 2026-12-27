(ns day10
  (:require [clojure.java.io :as io]
            ;[clojure.math :as math]
            [clojure.string :as s]
            [clojure.test :refer [deftest is]]
            ;[instaparse.core :as insta]
            ))

(defn spy [label x] (println label x) x)

(defn third [x] (nth x 2))
(defn fourth [x] (nth x 3))

()