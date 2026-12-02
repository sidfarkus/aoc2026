(ns advent-of-code.day-02
  (:require [clojure.string :as cs]))

(defn colormap [mapstr] (zipmap mapstr (range)))

(defn run-distance [program]
  (->> (partition 2 1 (map (colormap "roygbv") program))
       (map #(let [[first last] % diff (- last first)] (if (< diff 1) (+ diff 6) diff)))
       (reduce +)))

(defn part-1
  "Day 02 Part 1"
  [input]
  (run-distance (cons \r (cs/trim input))))

(defn part-2
  "Day 02 Part 2"
  [input]
  (run-distance (sort-by (colormap "rvbgyo") (cons \r (cs/trim input)))))
