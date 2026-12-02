(ns day1)

(defn solve [input sort-frequencies]
  (->> input
       (map parse-long)
       frequencies
       sort-frequencies
       (take 3)
       keys
       (reduce * 1)))

(defn part1 [input]
  (solve input #(sort-by val > %)))

(defn part2 [input]
  (solve input #(sort-by val < %)))

