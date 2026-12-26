(ns advent.2026.9
  (:require
    [clojure.string :as s]
    [util :as u]))

;; Input

(def input-filename "input.dat")

(defn parse-input [i]
  (->> i
       s/split-lines
       (mapv vec)))

(def input (->> (slurp input-filename) parse-input))
(def rows (count input))
(def cols (count (first input)))
(def grid-indexes (into #{} (for [i (range rows) j (range cols)] [i j])))

;; Part 1

(def all-traces #{\| \- \F \7 \J \L})

(def trace-connections
  {\| #{:up :down}
   \- #{:left :right}
   \F #{:down :right}
   \7 #{:down :left}
   \J #{:up :left}
   \L #{:up :right}
   \# #{}
   \. #{:up :down :left :right}})

(defn open? [trace direction]
  (boolean ((trace-connections trace) direction)))
(def closed? (complement open?))

(def vectors {:up [-1 0] :down [1 0] :right [0 1] :left [0 -1]})

(defn replace-space-with-sets [grid]
  (reduce
    (fn [g pos]
      (assoc-in g pos all-traces))
    grid
    (for [i (range rows) j (range cols) :when (= \. (get-in grid [i j]))] [i j])))

(def opposite
  {:up :down
   :down :up
   :left :right
   :right :left})

(defn set-to-trace [s]
  (if (< 1 (count s))
    s
    (first s)))

(defn collapse-neighbor [grid pos direction]
  "Given a position and direction, find the neighboring trace. If neighbor is a set of possibilities,
  remove any possibilities incompatible with the trace at `pos`."
  (let [trace (get-in grid pos \#)
        neighbor-coords (u/vector+ pos (vectors direction))
        neighbor-trace (get-in grid neighbor-coords \#)]
    (cond
      (and (set? trace) (< 1 (count trace)))
        grid
      (not (set? neighbor-trace))
        grid
      (open? trace direction)
        (assoc-in grid neighbor-coords (->> (filter #(open? % (opposite direction)) neighbor-trace)
                                            (into #{})
                                            set-to-trace))
      :else
        (assoc-in grid neighbor-coords (->> (filter #(closed? % (opposite direction)) neighbor-trace)
                                            (into #{})
                                            set-to-trace)))))

(defn collapse-neighbors [grid pos]
  (-> grid
      (collapse-neighbor pos :up)
      (collapse-neighbor pos :down)
      (collapse-neighbor pos :left)
      (collapse-neighbor pos :right)))

(defn collapse-all-positions [grid]
  (reduce collapse-neighbors grid (for [i (range -1 (inc rows)) j (range -1 (inc cols))] [i j])))

(defn collapse [grid]
  "Repeatedly call collapse logic on all positions until the grid does not change between iterations."
  (loop [g grid]
    (let [g' (collapse-all-positions g)]
      (if (= g g')
        g
        (recur g')))))

(defn remove-sets [grid]
  "Convert an indeterminate set of possibilities back to the `.` representation."
  (reduce
    (fn [grid pos]
      (let [trace (get-in grid pos)]
        (cond
          (and (set? trace) (< 1 (count trace))) (assoc-in grid pos \.)
          :else grid)))
    grid
    grid-indexes))

(def print-times {\| 2 \- 3 \F 5 \7 7 \L 11 \J 13})

(defn score-tile [grid [r c :as pos]]
  (let [trace (get-in grid pos)
        position-factor (+ 1 r (* 1000 c))]
    (if (print-times trace)
      (* (print-times trace) position-factor)
      0)))

(defn score-board [grid]
  (apply +
    (map #(score-tile grid %) grid-indexes)))

(defn solve [grid]
  (-> grid
      replace-space-with-sets
      collapse
      remove-sets
      score-board))

(solve input)

;; Part 2

(def partially-solved-board (-> input replace-space-with-sets collapse))

(defn build-union-find [grid]
  "Sets up the union-find algorithm by first initializing all positions into their own disjoint set,
  then unioning all connected positions."
  (let [initial-sets (reduce
                       (fn [s p] (u/make-set s p))
                       {}
                       (for [p grid-indexes :when (not= \# (get-in grid p))] p))]
    (reduce
      (fn [s [p d]]
        (let [neighbor (u/vector+ p (vectors d))]
          (if (and (s p) (s neighbor) (open? (get-in grid p) d) (#{\L \F \7 \J \- \|} (get-in grid p)))
            (u/union s [p neighbor])
            s)))
      initial-sets
      (for [p grid-indexes d [:up :down :left :right]] [p d]))))

(defn disconnect-cycles [grid]
  "Find neighboring indeterminate positions that belong to the same connected sets. These cannot be
  connected in the final solution, since this would introduce a cycle. Remove possibilities that
  would connect them."
  (let [union-find (build-union-find (remove-sets grid))]
    (reduce
      (fn [g [p d]]
        (let [neighbor (u/vector+ p (vectors d))]
          (if (and
                (set? (get-in g p))
                (set? (get-in g neighbor))
                (= (u/set-find union-find p) (u/set-find union-find neighbor)))
            (assoc-in g p (->> (filter (fn close-filter [t] (closed? t d)) (get-in g p))
                               (into #{})
                               set-to-trace
                               ))
            g)))
      grid
      (for [i grid-indexes d [:up :down :left :right]] [i d]))))

(defn solve-2 [grid]
  "Iteratively disconnect cycles, causing some indeterminate cases to become determined, then collapse all
  possibilities implied by this. Repeat until the grid converges."
  (loop [g grid]
    (let [g' (collapse (disconnect-cycles g))]
      (if (= g g')
        g
        (recur g')))))

(score-board (solve-2 partially-solved-board))
