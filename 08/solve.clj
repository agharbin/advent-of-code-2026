(ns advent.2026.8
  (:require
    [clojure.math :as m]))

;; Input

(def input-filename "input.dat")

(def re #"Seed: (.*)\nPassword start: (\d+)\nPassword length: (\d+)\n")

(defn parse-input [i]
  (let [[_ seed start length] (re-matches re i)]
    {:seed seed :start (parse-long start) :length (parse-long length)}))

(def input (->> (slurp input-filename) parse-input))
(def seed (:seed input))
(def seed-length (count seed))
(def start (dec (:start input)))
(def length (:length input))

;; Part 1

(defn compute-iteration [n]
  (if (< n seed-length)
    0
    (let [x (- n seed-length)]
      (inc (int (quot (- (m/sqrt (+ (* 8 x) 1)) 1) 2))))))

(defn compute-iteration-start [n]
  (if (zero? n)
    0
    (+ seed-length (quot (* n (dec n)) 2))))

(defn compute-character [n]
  (if (< n (count seed))
    ((vec seed) n)
    (let [i (compute-iteration n)
          start-index (compute-iteration-start i)
          offset (mod n start-index)]
      (compute-character (+ (dec i) (- (dec i) offset))))))

(apply str (map compute-character (range start (+ start length))))

;; Part 2

(def increment 100000000000000)
(def new-start (+ start increment))

(apply str (map compute-character (range new-start (+ new-start length))))
