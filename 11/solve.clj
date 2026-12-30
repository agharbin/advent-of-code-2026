(ns advent.2026.11
  (:require
    [clojure.core.match :as m]
    [clojure.string :as s]))

;; Input

(def input-filename "input.dat")

(def re-add #"acc = acc (\+|\-) (-?\d+)")
(def re-sub #"acc = (-?\d+) (\+|\-) acc")
(def re-addif #"acc = acc (\+|\-) (-?\d+) if acc (<|>) (-?\d+)")
(def re-subif #"acc = (-?\d+) (\+|\-) acc if acc (<|>) (-?\d+)")

(defn parse-line [i]
  (loop [re [re-add re-sub re-addif re-subif]]
    (if-let [result (re-matches (first re) i)]
      (m/match (vec (rest result))
        ["+" x "<" y] [\+ (parse-long x) \< (parse-long y)]
        ["+" x ">" y] [\+ (parse-long x) \> (parse-long y)]
        ["+" x] [\+ (parse-long x)]
        [x "-"] [\- (parse-long x)]
        [x "-" "<" y] [\- (parse-long x) \< (parse-long y)]
        [x "-" ">" y] [\- (parse-long x) \> (parse-long y)])
      (recur (rest re)))))

(defn parse-input [i]
  (->> i
       s/split-lines
       (mapv parse-line)))

(def input (->> (slurp input-filename) parse-input))

;; Part 1

(defn next-acc [acc instruction]
  (m/match instruction
    [\+ x \< y] (if (< acc y) (+ acc x) acc)
    [\+ x \> y] (if (> acc y) (+ acc x) acc)
    [\+ x] (+ acc x)
    [\- x] (- x acc)
    [\- x \< y] (if (< acc y) (- x acc) acc)
    [\- x \> y] (if (> acc y) (- x acc) acc)))

(defn solve []
  (reduce next-acc 2026 input))

(solve)

;; Part 2

;; The below code uses a [x y] representation for a range of integers with x=start and y=end inclusive both ways

(defn range-op
  "Apply an operation to both endpoints of a range."
  [op range]
  (vec (sort (map op range))))

(defn ranges-op
  "Apply an operation to a set of ranges."
  [op ranges]
  (into #{} (map #(range-op op %) ranges)))

(defn range-union
  "Find union of two ranges."
  [[s1 e1 :as r1] [s2 e2 :as r2]]
  (cond
    (<= s1 s2 (inc e1)) [[s1 (max e1 e2)]]
    (<= s2 s1 (inc e2)) [[s2 (max e1 e2)]]
    :else [r1 r2]))

(defn range-union-all
  "Find union across a collection of ranges."
  [input]
  (if (= 1 (count input))
    input
    (let [all-unions (for [i input j input :when (not= i j)] [(range-union i j) i j])
          [[ij] i j :as decreased] (first (filter #(= 1 (count (first %))) all-unions))]
      (if decreased
        (range-union-all (-> input (disj i) (disj j) (conj ij)))
        input))))

(defn range-intersect
  "Find intersection of two ranges."
  [[s1 e1 :as r1] [s2 e2 :as r2]]
  (cond
    (<= s1 s2 e1) [[s2 (min e1 e2)]]
    (<= s2 s1 e2) [[s1 (min e1 e2)]]
    :else []))

(defn intersect-seq
  "Find intersection of range r and each item of xs."
  [r xs]
  (range-union-all (into #{} (mapcat #(range-intersect r %) xs))))

(defn apply-operation
  "Apply the inverse of each transformation, keeping the results that intersect with the given constraint.
  Union the result with the untransformed result intersected with the converse constraint."
  [ranges op]
  (m/match op
    [\+ x] (ranges-op (fn [y] (- y x)) ranges)
    [\- x] (ranges-op (fn [y] (- x y)) ranges)
    [\+ x \< y] (range-union-all
                  (into #{}
                    (concat
                      (intersect-seq [Long/MIN_VALUE (dec y)] (ranges-op (fn [z] (- z x)) ranges))
                      (intersect-seq [y Long/MAX_VALUE] ranges))))
    [\+ x \> y] (range-union-all
                  (into #{}
                    (concat
                      (intersect-seq [(inc y) Long/MAX_VALUE] (ranges-op (fn [z] (- z x)) ranges))
                      (intersect-seq [Long/MIN_VALUE y] ranges))))
    [\- x \< y] (range-union-all
                  (into #{}
                    (concat
                      (intersect-seq [Long/MIN_VALUE (dec y)] (ranges-op (fn [z] (- x z)) ranges))
                      (intersect-seq [y Long/MAX_VALUE] ranges))))
    [\- x \> y] (range-union-all
                  (into #{}
                    (concat
                      (intersect-seq [(inc y) Long/MAX_VALUE] (ranges-op (fn [z] (- x z)) ranges))
                      (intersect-seq [Long/MIN_VALUE y] ranges))))))

(defn solve-2 []
  (let [result (reduce apply-operation #{[2026 2026]} (reverse input))]
    (apply + (map (fn [[s e]] (inc (- e s))) result))))

(solve-2)
