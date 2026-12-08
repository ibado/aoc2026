(ns day8
  (:require [clojure.string :as str]))

(defn part1 [input]
  (let [words (map #(str/split % #" ") input)
        seed (last (first words))
        start (parse-long (last (second words)))
        len (parse-long (last (last words)))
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

(defn part2 [input] 0)
