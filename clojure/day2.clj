(ns day2
  (:require [clojure.string :as str]))

(def pattern "roygbv")

(defn- steps-next [idx char]
  (let [target (str/index-of pattern char)
        diff (- target idx)]
    (cond
      (zero? diff) 6
      (neg? diff) (+ 6 diff)
      :else diff)))

(defn part1 [input]
  (first
   (reduce (fn [[cnt curr] target]
             (let [steps (steps-next curr target)]
               [(+ cnt steps) (str/index-of pattern target)]))
           [0 0]
           (first input))))

(defn part2 [input]
  (->> input
       first
       frequencies
       (mapcat (fn [[color cnt]] (repeat cnt color)))
       (sort-by #(str/index-of "rvbgyo" %))
       list
       part1))
