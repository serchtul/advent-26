(ns advent-26.day-6
  (:require
   [clojure.string :as s]
   [clojure.pprint :as pp]))

(def example "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")

(defn parse-links [input]
  (let [links  (->> input
                    s/split-lines
                    (map #(s/split % #"-" 2))
                    (map (fn [[a b]] [a (s/split b #",")])))]
    (for [[from arr] links
          to         arr
          link       [[from to] [to from]]]
      link)))

(defn adjacency-matrix [links]
  (reduce (fn [m [k v]]
            (assoc m k (-> k m (or #{}) (conj v))))
          {}
          links))

(defn value-at [cell direction location]
  (->> direction
       (mapv + cell)
       (get-in location)))

(defn must-go-down? [value cell adjacency location]
  (or (value-at cell [0 1] location)
      (->> [[0 0] [1 -1]]
           (map #(value-at cell % location))
           (every? (adjacency value)))))

(defn locations-matrix
  "Builds a 2-D rectangle with the assumed location of each light.
  The resulting matrix could be a rotation of the actual one.
  This function assumes a strictly 2D lattice rectange (does not degenerate into 1D)
  This process is memory inefficient, as it may create an oversized array for non-squares."
  [adjacency]
  (let [items      (count adjacency)
        candidates (-> items Math/sqrt Math/ceil int
                       (range 2 -1))
        len        (->> candidates
                        (filter #(zero? (mod items %)))
                        first)
        start      (->> adjacency
                        (filter #(-> % second count (= 2)))
                        first first)
        location   (vec (repeat len (vec (repeat len nil))))]
    (loop [to-add  (->> start
                        adjacency
                        (map #(vector [0 0] %))
                        (apply conj clojure.lang.PersistentQueue/EMPTY))
           visited #{start}
           result  (assoc-in location [0 0] start)]
      (if-not (peek to-add)
        result
        (let [[cell value]   (peek to-add)]
          (if (visited value)
            (recur (pop to-add) visited result)
            (let [direction (if (must-go-down? value cell adjacency result) [1 0] [0 1])
                  next-cell (mapv + cell direction)
                  next-to-add (->> value
                                   adjacency
                                   (map #(vector next-cell %))
                                   (apply conj (pop to-add)))]
              (recur next-to-add
                     (conj visited value)
                     (assoc-in result next-cell value)))))))))

; TODO: this only works for a square input
(defn center [locations]
  (let [coord (quot (count locations) 2)]
    (get-in locations [coord coord])))

(defn -main [] (let [input     (slurp "input_day_6.txt")
                     adjacency (->> example
                                    parse-links
                                    adjacency-matrix)
                     locations (locations-matrix adjacency)]
                 locations))
(-main)
