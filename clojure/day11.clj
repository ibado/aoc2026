(ns day11
  (:require [clojure.string :as str]))

(defn- process-instruction [acc [a _ b iff _ op bound :as ins]]
  (let [opf (if (= op "<") < >)
        an (parse-long a)
        bn (parse-long b)
        boundn (if iff (parse-long bound) nil)
        ans (cond
              (number? an) (- an acc)
              (number? bn) (+ acc bn)
              :else (assert false "unreachable"))]
    (if iff
      (if (opf acc boundn) ans acc)
      ans)))

(defn part1 [input]
  (->> input
       (map #(drop 2 (str/split % #" ")))
       (reduce process-instruction 2026)))

(defn part2 [input] 0)
