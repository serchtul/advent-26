(ns advent-26.day-3
  (:require
   [clojure.string :as s]
   [clojure.math.combinatorics :as combo]))

(defn rotate-90-deg [[y x]] [(- x) y])

(defn find-squares
  ([vertices line-filter-fn]
   (let [lines (as-> vertices $
                 (combo/permuted-combinations $ 2)
                 (filter line-filter-fn $)
                 (set $))]
     (loop [pending-lines lines
            square-count  0]
       (let [start (first pending-lines)
             slope (apply mapv - (reverse start))
             lines-found (->> slope
                              (iterate rotate-90-deg)
                              (take 4)
                              rest
                              (reductions (fn [[_ end] direction]
                                            (let [next-line (list end (mapv + end direction))]
                                              (if (contains? pending-lines next-line)
                                                next-line
                                                (reduced nil))))
                                          start)
                              (filter some?))
             next-count  (if (-> lines-found count (= 4)) (inc square-count) square-count)]
         (if (-> pending-lines count (> 1))
           (recur (apply disj pending-lines lines-found) next-count)
           next-count)))))
  ([vertices] (find-squares vertices any?)))

(defn tree-coordinates [matrix]
  (->> matrix
       (map-indexed (fn [r row]
                      (map-indexed (fn [c col]
                                     (when (= col \#) [r c]))
                                   row)))
       (mapcat identity)
       (filter some?)))

(defn horizontal-line? [[[y1 x1] [y2 x2]]]
  (or (= y1 y2) (= x1 x2)))

(defn -main []
  (let [matrix (->> "input_day_3.txt" slurp s/split-lines (map seq) tree-coordinates)]
    (println "Part 1 Solution:" (find-squares matrix horizontal-line?))
    (println "Part 2 Solution:" (find-squares matrix))))
