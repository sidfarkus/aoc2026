(ns advent-of-code.day-02
  (:require [clojure.string :as cs]))

(defn colormap [mapstr] (zipmap mapstr (range)))

(defn run-distance [program]
  (let [pairs (partition 2 1 (map (colormap "roygbv") program))]
      (->> pairs
           (map #(- (last %) (first %)))
           (map #(if (< % 1) (+ % 6) %))
           (reduce +))))

(defn part-1
  "Day 02 Part 1"
  [input]
  (run-distance (cons \r (cs/trim input))))

(defn part-2
  "Day 02 Part 2"
  [input]
  (run-distance (sort-by #((colormap "rvbgyo") %) (cons \r (cs/trim input)))))
