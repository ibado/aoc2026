(ns aoc
  (:require [clojure.string :as str]
            [clojure.java.io :as io]))

(defn- file-exists? [path] (.exists (io/file path)))

(def ^:private session (atom ""))

(defn- read-or-get-session! []
  (or (not-empty @session)
      (do
        (println "session:")
        (reset! session (read-line)))))

(defn- download [day]
  (let [url (format "https://adventofcode.com/2026/day/%d/input" day)]
    (->>
     (doto (.openConnection (java.net.URL. url))
       (.setRequestProperty "Cookie" (str "session=" (read-or-get-session!))))
     .getInputStream
     slurp)))

(defn- fetch-and-save [day path]
  (let [content (download day)]
    (spit path content)
    content))

(defn input-day [day]
  (assert (<= 1 day 12) "only ints from 1 to 12")
  (->>
   (let [path (format "../input/%d.txt" day)]
     (if (file-exists? path) (slurp path) (fetch-and-save day path)))
   (str/split-lines)))

(defn count-if [f l]
  (reduce (fn [count next] (if (f next) (inc count) count)) 0 l))

(defn sum-if [f l]
  (reduce (fn [sum next] (if (f next) (+ next sum) sum)) 0 l))

