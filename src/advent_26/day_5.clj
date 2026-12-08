(ns advent-26.day-5
  (:require
   [clojure.string :as s]))

(defn make-token [op]
  (fn [nums] (apply vector op (map parse-long (rest nums)))))

(defn tokenize [btn-list] (->> btn-list
                               (re-seq #"\[.+?\]")
                               (map #(s/replace % #"\[|\]" ""))
                               (map (fn [btn]
                                      (condp (comp first re-seq) btn
                                        #"^(\d)$"         :>> (make-token :append)
                                        #"^\*(\d)$"       :>> (make-token :*)
                                        #"^\/(\d)$"       :>> (make-token :/)
                                        #"^(\d)\-\>(\d)$" :>> (make-token :replace)
                                        #"oct"            :>> (constantly [:octal])
                                        #"bksp"           :>> (constantly [:backspace]))))))

(defn update-with-cap [state new-int new-str]
  (if (> new-int 9999) state {:int new-int :str new-str}))

(defn str-update [f] (fn [state] (let [new-str (f (:str state))
                                       new-int (parse-long new-str)]
                                   (update-with-cap state new-int new-str))))

(defn int-update [f] (fn [state] (let [new-int (f (:int state))
                                       new-str (str new-int)]
                                   (update-with-cap state new-int new-str))))

(defn parse [tokens] (map (fn [[expression & args]]
                            (let [n (first args)
                                  m (second args)]
                              (case expression
                                :append    (str-update #(if (= "0" %) (str n) (str % n)))
                                :*         (int-update (partial * n))
                                :/         (int-update #(quot % n))
                                :replace   (str-update #(s/replace % (-> n str re-pattern) (str m)))
                                :octal     (int-update #(->> % (format "%o") parse-long))
                                :backspace (str-update #(if (-> % count (= 1)) "0" (subs % 0 (dec (count %))))))))
                          tokens))

(defn to-state [n] {:int n :str (str n)})

(defn press-new-buttons
  "Gets all combinations of possible button presses that results when a seq of
  previously-pressed buttons' states is combined with a seq of new buttons to press."
  [fns states]
  (for [f fns s states]
    (f s)))

(defn get-known-numbers [buttons stop-at-pass?]
  (loop [pass-num      0
         known-numbers #{0}]
    (let [next-pass  (inc pass-num)
          next-known (->> known-numbers
                          (map to-state)
                          (press-new-buttons buttons)
                          (map :int)
                          (apply conj known-numbers))]
      (if (or (= known-numbers next-known) ; no new numbers, we're done
              (stop-at-pass? next-pass))
        (reduce + next-known)
        (recur next-pass next-known)))))

(defn -main []
  (let [buttons (-> "input_day_5.txt" slurp tokenize parse)]
    (println "Part 1 Solution:" (get-known-numbers buttons #(>= % 3)))
    (println "Part 2 Solution:" (get-known-numbers buttons (constantly false)))))
