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
   (let [instructions (-> program
                          seq
                          (conj \r); add start waypoint
                          )]
     (->> instructions
          rearrage-fn
          (#(list % (rest %)))
          (apply map distance-between)
          (reduce +))))
  ([program] (compute-distance program identity)))

(defn maximize-distance [instructions]
  (reduce (fn [v i]
            (let [sorted-idx (inc i)
                  distance   (distance-matrix (nth v i))
                  ordered    (sort-by distance > (drop sorted-idx v))]
              (concat (take sorted-idx v) ordered)))
          instructions
          (range (count instructions))))

(defn -main []
  (let [program (s/trim-newline (slurp "input_day_2.txt"))]
    (println "Day 1" (compute-distance program))
    (println "Day 2" (compute-distance program maximize-distance))))
