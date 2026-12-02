(ns advent-26.day-1
  (:require
   [clojure.string :as s]))

(defn solve [ids filter-fn]
  (->> ids
       (group-by identity)
       seq
       (map (fn [[n v]] [n (count v)]))
       (sort-by second >)
       filter-fn
       (map first)
       (reduce *)))

(defn -main []
  (let [ids (->> (slurp "input_day_1.txt")
                 s/split-lines
                 (map parse-long))]
    (println "Part 1 Solution:" (solve ids (partial take 3)))
    (println "Part 2 Solution:" (solve ids (partial take-last 3)))))

