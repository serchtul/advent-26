(ns advent-26.day-4
  (:require
   [clojure.string :as s]))

(defn color? [c] (not= \? c))

(defn bijective-modulo-n? [maybe-colors n]
  (->> maybe-colors
       (map #(hash-map :mod (mod %1 n) :color %2) (range))
       (filter #(-> % :color color?))
       distinct
       (group-by :mod)
       vals
       (every? #(-> % count (= 1)))))

(defn min-colors [barcode]
  (let [colors      (seq barcode)
        lower-bound (->> colors distinct (filter color?) count)]
    (if (zero? lower-bound)
      1
      (->> barcode
           count
           inc
           (range lower-bound)
           (some #(when (bijective-modulo-n? colors %) %))))))

(defn -main []
  (let [input (slurp "input_day_4.txt")]
    (println "Part 1 Solution:" (->> input s/split-lines (map min-colors) (reduce +)))
    (println "Part 2 Solution:" (-> input (s/replace #"\n" "") min-colors))))
