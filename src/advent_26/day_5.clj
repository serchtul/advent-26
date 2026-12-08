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

(defn str-update [f] (fn [state] (let [new-str (-> state :str f)]
                                   {:int (parse-long new-str) :str new-str})))

(defn int-update [f] (fn [state] (let [new-int (-> state :int f)]
                                   {:int new-int :str (str new-int)})))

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

(defn press-new-buttons
  "Gets all combinations of possible button presses that results when a seq of
  previously-pressed buttons is combined with a seq of new buttons to press."
  [new previous]
  (for [f1 new f2 previous] (comp f1 f2)))

(defn get-known-numbers [btn-labels]
  (let [initial-state {:int 0 :str "0"}
        button-fns  (parse (tokenize btn-labels))
        known-at-3-presses (reduce
                            (fn [{:keys [known-nums pressed]} button-fns]
                              (let [next-fns (->> pressed
                                                  (press-new-buttons button-fns)
                                                  (map #(vector % (:int (% initial-state))))
                                                  (filter #(->> % second (contains? known-nums) not)))]
                                {:known-nums  (->> next-fns
                                                   (map second)
                                                   (apply conj known-nums))
                                 :pressed (map first next-fns)}))
                            {:known-nums #{0} :pressed [identity]}
                            (repeat 3 button-fns))]
    (->> known-at-3-presses
         :known-nums
         (reduce +))))

(defn -main []
  (let [btn-labels (slurp "input_day_5.txt")]
    (println "Part 1 Solution:" (get-known-numbers btn-labels))))
