(ns day2
  (:require [clojure.string :as str]))

(defn- steps-next [curr next]
  (let [diff (- next curr)]
    (cond
      (zero? diff) 6
      (neg? diff) (+ 6 diff)
      :else diff)))

(defn part1 [input]
  (first
   (reduce (fn [[cnt curr] target]
             (let [next (str/index-of "roygbv" target)
                   steps (steps-next curr next)]
               [(+ cnt steps) next]))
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
