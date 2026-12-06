(ns day6
  (:require [clojure.string :as str]))

(defn- parse-graph [input]
  (->>
   (map #(str/split % #"-|,") input)
   (map #(map parse-long %))
   (reduce (fn [acc [v & us]]
             (reduce (fn [acc u]
                       (-> acc
                           (update v (fnil conj #{}) u)
                           (update u (fnil conj #{}) v)))
                     acc us))
           {})))

(defn- eccentricity [graph v]
  (loop [queue (conj clojure.lang.PersistentQueue/EMPTY v)
         visited #{v}
         distances {v 0}]
    (if (not-empty queue)
      (let [v (peek queue)
            next (->> (graph v)
                      (filter #(not (visited %))))]
        (recur
         (into (pop queue) next)
         (into visited next)
         (reduce #(assoc %1 %2 (inc (distances v)))
                 distances next)))
      (apply max (vals distances)))))

(defn part1 [input]
  (let [g (parse-graph input)]
    (->> (keys g)
         (map (fn [v]
                [v (eccentricity g v)]))
         (apply min-key second)
         first)))

(defn part2 [input] 0)
