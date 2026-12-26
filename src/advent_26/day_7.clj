(ns advent-26.day-7
  (:require
   [clojure.string :as s]))

(defn with-map [points] (fn [p] (-> p points eval (apply [points]))))

(defn point [x y]
  (println "is at" [x, y])
  (constantly (mapv parse-long [x y])))

(defn relative [x y a-ref]
  (fn [points]
    (println (mapv parse-long [x y]) "from" a-ref)
    (let [a     ((with-map points) a-ref)
          delta (mapv parse-long [x y])]
      (mapv + a delta))))

(defn between [& refs]
  (fn [points]
    (println "between" refs)
    (->> refs
         (map (with-map points))
         (apply mapv +)
         (mapv #(/ % 2)))))

(defn parsed [f]
  (fn [[_ n & args]] [n `(~f ~@args)]))

(defn parse-line [line]
  (condp re-matches line
    #"(\w+) is at (-?\d+),(-?\d+)" :>> (parsed point)
    #"(\w+) is ([+-]?\d+),([+-]?\d+) from (\w+)" :>> (parsed relative)
    #"(\w+) is between (\w+) and (\w+)" :>> (parsed between)))

(defn -main []
  (let [input        (slurp "input_day_7.txt")
        instructions (->> input
                          s/split-lines
                          (map parse-line)
                          (mapcat identity)
                          (apply assoc {}))
        find-point   (with-map instructions)]
    (println "Part 1 Solution:" (find-point "SHOVEL"))))
