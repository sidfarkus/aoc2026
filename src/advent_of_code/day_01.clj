(ns advent-of-code.day-01
  (:require [clojure.string :as cs]))

(defn sorted-nth [nums f] (->> nums
                             (map read-string)
                             frequencies
                             (sort-by val f)
                             (take 3)
                             (map first)
                             (reduce *)))
(defn part-1
  "Day 01 Part 1"
  [input]
  (sorted-nth (cs/split-lines input) >))

(defn part-2
  "Day 01 Part 2"
  [input]
  (sorted-nth (cs/split-lines input) <))
