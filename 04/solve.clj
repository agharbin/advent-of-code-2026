(ns advent.2026.4
  (:require
    [clojure.string :as s]
    [clojure.set :as set]
    [util :as u]))

;; Input

(def input-filename "input.dat")

(defn parse-input [i]
  (->> i
       s/split-lines
       (map vec)))

(def input (->> (slurp input-filename) parse-input))

;; Part 1

(defn split [xs n]
  (partition n n (repeat \?) xs))

(defn consistent? [partitions]
  (let [columns (u/transpose partitions)
        column-values (map set columns)]
    (every? #(>= 1 (count (set/difference % #{\?}))) column-values)))

(defn compute-score [s]
  (loop [xs (range 1 (inc (count s)))]
    (let [n (first xs)]
      (if (consistent? (split s n))
        n
        (recur (rest xs))))))

(defn solve []
  (apply + (map compute-score input)))

(solve)

;; Part 2

(defn solve-2 []
  (->> (apply concat input) vec compute-score))

(solve-2)
