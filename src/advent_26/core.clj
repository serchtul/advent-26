(ns advent-26.core
  (:gen-class))

(defn -main [& args]
  (let [filename (first args)]
    (if-let [ns-sym (some->> filename
                             (str "advent-26.")
                             symbol)]
      (try
        (require ns-sym)
        (if-let [main-fn (ns-resolve ns-sym '-main)]
          (main-fn)
          (println (str ns-sym " has no -main function")))
        (catch java.io.FileNotFoundException _
          (println (str "No solution found for '" filename "'"))))
      (println "Usage: lein run <filename> (e.g. lein run day-1)"))))
