(ns adventofcode-2026.day-01
  (:require
   [clojure.test :as t]
   [utils :as u]))

(def input (u/line-seq-input *ns*))

(defn part-1-solver [input]
  (->> input
       (frequencies)
       (sort-by second >)
       (take 3)
       (map key)
       (map parse-long)
       (apply *)))

(defn part-2-solver [input]
  (->> input
       (frequencies)
       (sort-by second <)
       (take 3)
       (map key)
       (map parse-long)
       (apply *)))

(t/deftest part-1-test
  (t/is (= 122120325 (part-1-solver input))))

(t/deftest part-2-test
  (t/is (= 134809948 (part-2-solver input))))
