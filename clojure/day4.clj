(ns day4
  (:require [clojure.string :as str]
            [clojure.math.combinatorics :as combo]))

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

(defn- match [barcode n]
  (let [barcode-len (count barcode)
        barcode-ext (rem barcode-len n)]
    (->>  (apply str (repeat barcode-ext \?))
          (str barcode)
          (partition n)
          (apply map list)
          (map (fn [l] (filter #(not= \? %) l)))
          (filter #(not= (count (distinct %)) 1))
          (every? empty?))))

(defn part2 [input]
  (let [barcode (str/join input) len (count barcode)]
    (loop [i 1]
      (if (and (< i len) (not (match barcode i)))
        (recur (inc i)) i))))
