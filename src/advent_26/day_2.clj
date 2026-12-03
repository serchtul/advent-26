(ns advent-26.day-2
  (:require
   [clojure.string :as s]))

(def start-point \r)
(def waypoints [\r \o \y \g \b \v])

(def distance-matrix (let [distances (->> waypoints count inc (range 1))
                           pointcut  (partial subvec waypoints)]
                       (->> distances
                            (map #(concat (pointcut %) (pointcut 0 %)))
                            (map #(zipmap % distances))
                            (zipmap waypoints))))

(defn distance-between [start end]
  (get-in distance-matrix [start end]))

(defn compute-distance
  ([program rearrage-fn]
   (->> program
        seq
        rearrage-fn
        (#(list (conj % start-point) %))
        (apply map distance-between)
        (reduce +)))
  ([program] (compute-distance program identity)))

(defn maximize-distance [instructions]
  (sort-by (distance-matrix start-point) > instructions))

(defn -main []
  (let [program (s/trim-newline (slurp "input_day_2.txt"))]
    (println "Part 1" (compute-distance program))
    (println "Part 2" (compute-distance program maximize-distance))))
