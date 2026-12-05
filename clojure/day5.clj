(ns day5
  (:require
   [clojure.string :as str]
   [clojure.math.combinatorics :as combo]))

(defn- operand [op] (parse-long (subs op 1)))

(defn- perform-operation [op curr]
  (cond
    (parse-long op) (+ (* curr 10) (parse-long op))
    (str/starts-with? op "*") (* (operand op) curr)
    (str/starts-with? op "/") (quot curr (operand op))
    (= "oct" op) (parse-long (format "%o" curr))
    (= "bksp" op) (quot curr 10)
    :else (parse-long
           (apply
            str/replace
            (concat [(str curr)]
                    (rest (re-matches #"(\d+)->(\d+)" op)))))))

(defn part1 [input]
  (let [raw-buttons
        (->> (str/split (first input) #" ")
             (map #(str/replace % "[" ""))
             (map #(str/replace % "]" "")))
        combs (concat (combo/selections raw-buttons 1)
                      (combo/selections raw-buttons 2)
                      (combo/selections raw-buttons 3))]
    (->>  combs
          (map #(reduce (fn [acc it]
                          (perform-operation it acc)) 0 %))
          distinct
          (reduce + 0))))

(defn part2 [input] 0)



