(ns advent.2026.3
  (:require
    [clojure.string :as s]))

;; Input

(def input-filename "input.dat")

(defn parse-input [i]
  (->> i
       s/split-lines
       (mapv vec)))

(def input (->> (slurp input-filename) parse-input))

;; Part 1

(def rows (count input))
(def cols (count (first input)))
(def coordinates (for [i (range rows) j (range cols)] [i j]))
(def possible-squares
  (for [c coordinates offset (range (- rows (apply max c))) :when (pos? offset)] [c offset]))

(defn tree? [coords] (= \# (get-in input coords \.)))

(defn square? [[r c] offset]
  (every? tree? [[r c] [r (+ c offset)] [(+ r offset) c] [(+ offset r) (+ offset c)]]))

(defn solve []
  (apply +
    (for [[c offset] possible-squares] (if (square? c offset) 1 0))))

(solve)

;; Part 2

(def tree-coords (for [i (range rows) j (range cols) :when (tree? [i j])] [i j]))
(def tree-pairs (into #{} (for [p1 tree-coords p2 tree-coords :when (not= p1 p2)] #{p1 p2})))

(defn possible-squares-from-edge
  "For a given line (r1, c1) -> (r2, c2) that is a potential square edge, compute both
  possible squares: one to the right and one to the left using rotations."
  [[[r1 c1 :as p1] [r2 c2 :as p2]]]
  (let [dr (- r2 r1)
        dc (- c2 c1)]
    [#{p1 p2 [(- r1 dc) (+ c1 dr)] [(-> r1 (- dc) (+ dr)) (-> c1 (+ dr) (+ dc))]}
     #{p1 p2 [(+ r1 dc) (- c1 dr)] [(-> r1 (+ dc) (+ dr)) (-> c1 (- dr) (+ dc))]}]))

(def squares
  ;; Transform edge #{p1 p2} sets to vectors, arbitrarily choosing a direction p1 -> p2 or
  ;; p2 -> p1 to avoid double counting. Since a single edge can be part of multiple squares,
  ;; use a set to deduplicate possible squares before testing.
  (let [possible-square-edges (map vec tree-pairs)]
    (->> (map possible-squares-from-edge possible-square-edges)
         (reduce into #{})
         (filter #(every? tree? %)))))

(defn solve-2 []
  (count squares))

(solve-2)
