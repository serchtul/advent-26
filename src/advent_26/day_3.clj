(ns advent-26.day-3
  (:require
   [clojure.string :as s]
   [clojure.math.combinatorics :as combo]))

(defn tree-positions-in-row [row]
  (->> row
       (map-indexed #(when (= %2 \#) %1))
       (filter some?)))

(defn length [[start end]] (abs (- end start)))

(defn find-squares [matrix]
  (let [h-lines (->> matrix
                     (map tree-positions-in-row)
                     (map #(-> % (combo/combinations 2) set))
                     vec)]
    (->> h-lines
         (map-indexed (fn [r lines]
                        (filter #(contains? (get h-lines (-> % length (+ r))) %)
                                lines)))
         (map count)
         (reduce +))))

(defn -main []
  (let [matrix (->> "input_day_3.txt" slurp s/split-lines (map seq))]
    (find-squares matrix)))
