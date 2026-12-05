(defproject advent-26 "1.0.0"
  :description "Practicing my hand-coding skills by solving Xmas-themed problems!"
  :license {:name "EPL-2.0"
            :url "https://www.eclipse.org/legal/epl-2.0/"}
  :dependencies [[org.clojure/clojure "1.12.2"]
                 [org.clojure/math.combinatorics "0.3.2"]]
  :main ^:skip-aot advent-26.core
  :target-path "target/%s"
  :profiles {:uberjar {:aot :all
                       :jvm-opts ["-Dclojure.compiler.direct-linking=true"]}})
