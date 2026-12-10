(ns day10
  (:require [grid] [aoc]))

(defn- solve-robot [{mx :mx :as g} start]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY start)
         visited #{start}
         distances {start 0}]
    (if (not-empty queue)
      (let [p (peek queue)
            next (->> grid/orthogonals
                      (map #(grid/sum-point p %))
                      (filter #(not (visited %)))
                      (filter #(#{\. \S} (get-in mx %))))]
        (recur
         (into (pop queue) next)
         (into visited next)
         (reduce #(assoc %1 %2 (inc (distances p)))
                 distances next)))
      (apply min
             (vals
              (select-keys distances (grid/find-all g \S)))))))

(defn- solve-grid [g]
  (reduce (fn [total start] (+ total (solve-robot g start)))
          0
          (grid/find-all g \@)))

(defn part1 [input]
  (->>  input
        (partition-by #(empty? %))
        (filter #(not (every? empty? %)))
        (map #(solve-grid (grid/parse %)))
        (reduce * 1)))

(defn part2 [input] 0)
