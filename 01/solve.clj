(ns advent.2026.1
  (:require
    [clojure.string :as s]))

;; Input

(defn parse-input [i]
  (->> i
       s/split-lines
       (map parse-long)))

(def input (->> (slurp "input.dat") parse-input))

;; Part 1

(defn solve [i]
  (->> i
       frequencies
       (sort-by second)
       (take-last 3)
       (map first)
       (apply *)))

(solve input)

;; Part 2

(defn solve-2 [i]
  (->> i
       frequencies
       (sort-by second)
       (take 3)
       (map first)
       (apply *)))

(solve-2 input)
