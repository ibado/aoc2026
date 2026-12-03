(ns day3
  (:require [grid]))

(defn count-squares [{:keys [mx rows cols]} [x y :as point]]
  (loop [[nx ny :as next] (grid/sum-point point [0 1])
         cnt 0]
    (if (grid/in-range next rows cols)
      (recur (grid/sum-point next [0 1])
             (if
              (= \#
                 (get-in mx next)
                 (get-in mx [(+ x (- ny y)) y])
                 (get-in mx [(+ nx (- ny y)) ny]))
               (inc cnt)
               cnt))
      cnt)))

(defn part1 [input]
  (let [{mx :mx :as g} (grid/parse input)]
    (reduce (fn [cnt point]
              (if (= (get-in mx point) \#)
                (+ cnt (count-squares g point))
                cnt))
            0
            (grid/points g))))

(defn part2 [input] 0)
