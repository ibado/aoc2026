(ns day9 (:require [grid]))

(def time-by-tile {\| 2 \- 3 \F 5 \7 7 \L 11 \J 13})

(def traces {:up #{\F \7 \|}
             :down #{\L \J \|}
             :left #{\F \L \-}
             :right #{\J \7 \-}})

(def connections {#{:up :down} \|
                  #{:left :right} \-
                  #{:up :left} \J
                  #{:up :right} \L
                  #{:down :right} \F
                  #{:down :left} \7})

(defn- connects? [dir c] (contains? (traces dir) c))

(defn- blocked?  [dir c] (and (not= \. c) (not (connects? dir c))))

(defn- solve-trace [mx p]
  (let [[right down left up]
        (map #(get-in mx (grid/sum-point p %))
             grid/orthogonals)]
    (cond
      (and
       (connects? :up up)
       (connects? :down down)) (connections #{:up :down})
      (and
       (connects? :left left)
       (connects? :right right)) (connections #{:left :right})
      (and
       (connects? :up up)
       (connects? :right right)) (connections #{:up :right})
      (and
       (connects? :down down)
       (connects? :right right)) (connections #{:down :right})
      (and
       (connects? :up up)
       (connects? :left left)) (connections #{:up :left})
      (and
       (connects? :down down)
       (connects? :left left)) (connections #{:down :left})
      (and
       (blocked? :up up)
       (blocked? :down down)) (connections #{:left :right})
      (and
       (blocked? :left left)
       (blocked? :right right)) (connections #{:up :down})
      (and
       (blocked? :up up)
       (blocked? :right right)) (connections #{:down :left})
      (and
       (blocked? :down down)
       (blocked? :right right)) (connections #{:up :left})
      (and
       (blocked? :up up)
       (blocked? :left left)) (connections #{:down :right})
      (and
       (blocked? :down down)
       (blocked? :left left)) (connections #{:up :right})
      :else \.)))

(defn- pass [g mx]
  (reduce (fn [mx p]
            (assoc-in mx p (solve-trace mx p)))
          mx
          (filter #(= \. (get-in mx %)) (grid/points g))))

(defn part1 [input]
  (let [g (grid/parse input)]
    (loop [mx (g :mx)]
      (let [new-mx (pass g mx)]
        (if (= new-mx mx)
          (reduce (fn [total [x y :as p]]
                    (let [c (get-in mx p)
                          time (time-by-tile c)]
                      (if time
                        (+ total (* time (+ 1 x (* 1000 y))))
                        total)))
                  0
                  (grid/points g))
          (recur new-mx))))))

(defn part2 [input] 0)
