(ns day8
  (:require [clojure.string :as str]))

(defn- parse-input [input]
  (let [[seed start len] (map #(last (str/split % #": ")) input)]
    [seed (parse-long start) (parse-long len)]))

(defn part1 [input]
  (let [[seed start len] (parse-input input)
        target-len (+ start len)]
    (loop [stream seed
           fst 0
           snd 1]
      (if (< (count stream) target-len)
        (recur
         (str stream (str/reverse (subs stream fst (+ snd fst))))
         (inc fst)
         (inc snd))
        (subs stream (dec start) (dec (+ start len)))))))

(defn- char-at [i seed]
  (let [len (count seed)]
    (if (< i len)
      (subs seed i (inc i))
      (let [m (- i len)
            k (quot (inc (long (.sqrt (biginteger (inc (* 8 m)))))) 2)
            j (- i (+ len (quot (* k (dec k)) 2)))]
        (recur (- (* 2 k) 2 j) seed)))))

(defn part2 [input]
  (let [[seed start len] (parse-input input)
        start (+ 100000000000000 start)
        target-len (+ start len)]
    (->> (range (dec start) (dec target-len))
         (map #(char-at % seed))
         (apply str))))

