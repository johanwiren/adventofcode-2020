(ns adventofcode-2026.day-05
  (:require
   [clojure.test :as t]
   [utils :as u]))

(defn oct [n]
  (loop [oct 0
         n n
         mul 1]
    (if (zero? n)
      oct
      (recur (+ oct 
                (* (mod n 8) mul))
             (quot n 8)
             (* mul 10)))))

(defn xs-to-ys [x y]
  (fn [n]
    (if (= x n)
      y
      (loop [res 0
             n n
             mul 1]
        (if (zero? n)
          res
          (let [digit (mod n 10)
                res-digit (if (= x digit) y digit)]
            (recur (+ res (* mul res-digit))
                   (quot n 10)
                   (* mul 10))))))))

(defn literal [x]
  (fn [n] (-> n (* 10) (+ x))))

(defn times [x]
  (fn [n] (* n x)))

(defn bksp [n]
  (quot n 10))

(defn div [x]
  (fn [n]
    (quot n x)))

(def btn
  ;; [oct] [1->9] [9] [/3] [0->5] [*9] [bksp] [*7] [4]
  {"[oct]" oct
   "[1->9]" (xs-to-ys 1 9)
   "[9]" (literal 9) 
   "[/3]" (div 3) 
   "[0->5]" (xs-to-ys 0 5)
   "[*9]" (times 9) 
   "[bksp]" bksp 
   "[*7]" (times 7) 
   "[4]" (literal 4)})

(defn triplets [xs]
  (let [v (vec xs)
        n (count v)]
    (for [i (range n)
          j (range n)
          k (range n)]
      [(get v i) (get v j) (get v k)])))

(defn micro [btns]
  (reduce (fn [acc btn]
            (btn acc))
          0
          btns))

(defn part-1-solver []
  (->> (vals btn)
       (triplets)
       (set)
       (map micro)
       (set)
       (apply +)))

(defn limit-4 [btn]
  (fn [n]
    (let [res (btn n)]
      (if (<= res 9999) res n))))

(defn part-2-solver []
  (let [btns (map limit-4 (vals btn))]
    (u/search
     {:q (into u/dfs-queue (map #(vector % 0)) btns)
      :seen #{}}
     (fn [{:keys [q seen]}]
       (when (empty? q)
         (apply + seen)))
     (fn [{:keys [q seen] :as state}]
       (let [[btn input] (peek q)
             digits (btn input)
             next-q (pop q)]
         (if (seen digits)
           (assoc state :q next-q)
           {:seen (conj seen digits)
            :q (into next-q (map #(vector % digits) btns))}))))))

(t/deftest part-1-test
  (t/is (= 25445 (part-1-solver))))

(t/deftest part-2-test
  (t/is (= 38265882 (part-2-solver))))
