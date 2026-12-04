(ns day4
  (:require [clojure.math.combinatorics :as combo]))

(defn- test-barcode [b1 b2]
  (every? identity
          (map #(or (= \? %1) (= \? %2) (= %1 %2)) b1 b2)))

(defn- gen-barcode [pattern len]
  (let [times (inc (quot len (count pattern)))]
    (subs (apply str (repeat times pattern)) 0 len)))

(defn- not-match [combs barcode len]
  (not-any? #(test-barcode barcode %)
            (map #(gen-barcode % len)
                 (map #(apply str %) combs))))

(defn- count-prints [barcode]
  (if (= barcode (apply str (repeat (count barcode) \?))) 1
      (let [barcode-len (count barcode)
            colors (remove #{\?} (distinct barcode))]
        (loop [combs-len 1
               combs (combo/selections colors combs-len)]
          (if (and (<= (inc combs-len) barcode-len)
                   (not-match combs barcode barcode-len))
            (recur
             (inc combs-len)
             (combo/selections colors (inc combs-len)))
            combs-len)))))

(defn part1 [input]
  (reduce (fn [cnt it] (+ cnt (count-prints it))) 0 input))

(defn part2 [input] 0)
