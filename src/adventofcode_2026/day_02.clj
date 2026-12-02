(ns adventofcode-2026.day-02
  (:require
   [clojure.test :as t]
   [utils :as u]))

(def input (u/line-seq-input *ns*))

(def waypoints [:r :o :y :g :b :v])

(defn parse [input]
  (map (comp keyword str) (first input)))

(defn next-pos [vec pos k]
  (let [mod-pos (mod pos (count vec))]
    (let [cand (.indexOf (subvec vec mod-pos) k)]
      (if (< 0 cand)
        (+ pos cand)
        (+ pos (- (count vec) mod-pos) (.indexOf vec k))))))

(defn part-1-solver [input]
  (let [program (parse input)]
    (reduce
     #(next-pos waypoints %1 %2)
     0
     program)))

(defn best-move [vec {:keys [pos moves]}]
  (let [move-keys (keys moves)
        best (apply max-key #(next-pos vec pos %) move-keys)]
    {:pos (next-pos vec pos best)
     :moves (update moves best dec)}))

(defn purge-moves [{:keys [pos moves]}]
  (let [zero-keys
        (->>
         moves
         (filter #(zero? (second %)))
         (map key))]
    {:pos pos
     :moves (apply dissoc moves zero-keys)}))

(defn part-2-solver [input]
  (let [moves
        (->> input
             parse
             (map #(hash-map % 1))
             (apply merge-with +))]
    (->>
     {:pos 0 :moves moves}
     (iterate (comp purge-moves #(best-move waypoints %)))
     (drop-while (comp seq :moves))
     first
     :pos)))

(t/deftest part-1-test
  (t/is (= 3457 (part-1-solver input))))

(t/deftest part-2-test
  (t/is (= 5581 (part-2-solver input))))
