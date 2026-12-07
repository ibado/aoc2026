(ns day7
  (:require [clojure.string :as str]
            [grid]))

(defn- parse-point [s]
  (map parse-long (str/split s #",")))

(defn- parse-input [input]
  (let [segments (map #(str/split % #" ") input)
        m (reduce (fn [m it]
                    (if (= (it 2) "at")
                      (assoc m (first it)
                             (parse-point (last it)))
                      m)) {} segments)
        m (reduce (fn [m it]
                    (if (not (#{"between" "at"} (it 2)))
                      (assoc m (first it)
                             (conj (parse-point (it 2))
                                   (last it)))
                      m))
                  m segments)
        m (reduce (fn [m it]
                    (if (= (it 2) "between")
                      (assoc m (first it) [(it 3) (it 5)])
                      m))
                  m segments)]
    m))

(defn part1 [input]
  (let [m (parse-input input)]
    (letfn [(aux [x]
              (cond (and (string? (first x))
                         (string? (second x)))
                    (grid/mid-point
                     (aux (m (first x)))
                     (aux (m (second x))))
                    (string? (first x))
                    (grid/sum-point (aux (m (first x)))
                                    [(second x) (nth x 2)])
                    :else x))]
      (str/join "," (aux (m "SHOVEL"))))))

(defn part2 [input] 0)
