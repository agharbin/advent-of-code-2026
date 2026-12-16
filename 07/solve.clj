(ns advent.2026.7
  (:require
    [clojure.string :as s]
    [clojure.set :as set]
    [clojure.core.match :as m]
    [util :as u]
    [matrix :as mtr]))

;; Input

(def input-filename "input.dat")

(defn parse-pair [s]
  (let [[x y] (s/split s #",")]
    [(parse-long x) (parse-long y)]))

(defn parse-line [s]
  (let [components (s/split s #" ")
        result (m/match components
                [n "is" "at" position] [n [:at (parse-pair position)]]
                [n "is" offset "from" m] [n [:offset m (parse-pair offset)]]
                [n "is" "between" m "and" o] [n [:between m o]]
                :else nil)]
    result))

(defn parse-input [i]
  (->> i
       s/split-lines
       (map parse-line)))

(def input (->> (slurp input-filename) parse-input))

;; Part 1

(def input-map (into {} input))

(def find-value
  (memoize
    (fn [n]
      (m/match (input-map n)
        [:at p] p
        [:offset a offset] (u/vector+ (find-value a) offset)
        [:between a b] (let [[x1 y1] (find-value a)
                             [x2 y2] (find-value b)]
                         [(quot (+ x1 x2) 2) (quot (+ y1 y2) 2)])
        :else [(input-map n) "ERROR"]
        ))))

(defn solve []
  (find-value "SHOVEL"))

(solve)

;; Part 2

(defn select-x [[x y]] x)
(defn select-y [[x y]] y)

(defn solve-2 [selector target]
  (let [coefficients 
          (mapcat (fn [kv]
                    (m/match kv
                      [n1 [:at coords]]  [{n1 1, "c" (bigint (selector coords))}]
                      [n1 [:offset n2 coords]] [{n1 1, n2 -1, "c" (bigint (selector coords))}]
                      [n1 [:between n2 n3]] [{n1 2, n2 -1, n3 -1, "c" 0N}]
                      :else nil))
                  input)
        variables
          (->> (mapcat keys coefficients)
               (into #{})
               (#(set/difference % #{"c"}))
               sort
               vec
               (#(conj % "c")))
        to-index (set/map-invert variables)
        equations
          (let [matrix (vec (repeat (count coefficients) (vec (repeat (count variables) 0N))))
                matrix (loop [xs coefficients
                              m matrix
                              n 0]
                         (if (seq xs)
                           (recur 
                             (rest xs)
                             (reduce (fn [m [k v]] (assoc-in m [n (to-index k)] v)) m (first xs))
                             (inc n))
                           m))]
            matrix)
        solution (mtr/gaussian-elimination equations)]
    (loop [xs solution]
      (when (seq xs)
        (let [row (first xs)]
          (if (= 1 (row (to-index target)))
            (row (to-index "c"))
            (recur (rest xs))))))))

[(long (solve-2 select-x "X")) (long (solve-2 select-y "X"))]
