(ns day3
  (:require [grid]))

(def right [0 1])

(defn- count-squares1 [{:keys [mx rows cols]} [x y :as point]]
  (loop [[nx ny :as next] (grid/sum-point point right)
         cnt 0]
    (if (grid/in-range next rows cols)
      (recur (grid/sum-point next right)
             (if
              (= \#
                 (get-in mx next)
                 (get-in mx [(+ x (- ny y)) y])
                 (get-in mx [(+ nx (- ny y)) ny]))
               (inc cnt)
               cnt))
      cnt)))

(defn- count-squares2 [{:keys [mx rows cols]} [x y :as point]]
  (loop [[nx ny :as next] (grid/sum-point point right)
         cnt 0]
    (if (grid/in-range next rows cols)
      (recur (if (= ny (dec cols))
               [(inc nx) (inc y)]
               (grid/sum-point next right))
             (let [dx (- nx x) dy (- ny y)]
               (if
                (= \#
                   (get-in mx next)
                   (get-in mx [(- x dy) (+ y dx)])
                   (get-in mx [(- nx dy) (+ ny dx)]))
                 (inc cnt)
                 cnt)))
      cnt)))

(defn solve [input count-func]
  (let [{mx :mx :as g} (grid/parse input)]
    (reduce (fn [cnt point]
              (if (= (get-in mx point) \#)
                (+ cnt (count-func g point))
                cnt))
            0
            (grid/points g))))

(defn part1 [input] (solve input count-squares1))

(defn part2 [input] (solve input count-squares2))
