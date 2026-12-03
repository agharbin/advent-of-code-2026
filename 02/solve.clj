(ns advent.2026.2
  (:require
    [clojure.string :as s]
    [clojure.set :as set]))

;; Input

(def input-file "input.dat")

(defn parse-input [i]
  (vec (s/trim i)))

(def input (->> (slurp input-file) parse-input))

;; Part 1

(def pattern [\r \o \y \g \b \v])
(def indexes (set/map-invert pattern))
(def num-colors (count pattern))
(def initial-position \r)

(defn dist [start end]
  (let [x (- (indexes end) (indexes start))]
    (if (zero? x)
      num-colors
      (mod x num-colors))))

(defn solve [i]
  (let [full-seq (conj (seq i) initial-position)]
    (->> full-seq
      (partition 2 1)
      (map #(apply dist %))
      (apply +))))

(solve input)

;; Part 2

(def dest-by-dist
  (into {}
    (for [i pattern j pattern] [[i (dist i j)] j])))

(def freqs (frequencies input))

(defn solve-2 [i]
  (loop [fs freqs
         total 0
         curr initial-position]
    (let [d6 (dest-by-dist [curr 6])
          d5 (dest-by-dist [curr 5])
          d4 (dest-by-dist [curr 4])
          d3 (dest-by-dist [curr 3])
          d2 (dest-by-dist [curr 2])
          d1 (dest-by-dist [curr 1])
          have-left? (fn [x] (pos? (get fs x 0)))
          remove-one (fn [x] (update fs x dec))]
      (cond
        (have-left? d6) (recur (remove-one d6) (+ total 6) d6)
        (have-left? d5) (recur (remove-one d5) (+ total 5) d5)
        (have-left? d4) (recur (remove-one d4) (+ total 4) d4)
        (have-left? d3) (recur (remove-one d3) (+ total 3) d3)
        (have-left? d2) (recur (remove-one d2) (+ total 2) d2)
        (have-left? d1) (recur (remove-one d1) (+ total 1) d1)
        :else total))))

(solve-2 input)
