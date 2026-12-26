(ns advent.2026.10
  (:require
    [clojure.string :as s]
    [util :as u]))

;; Input

(def input-filename "input.dat")

(defn parse-input [i]
  (->> (s/split i #"\n\n")
       (map s/split-lines)
       (mapv #(mapv vec %))))

(def input (->> (slurp input-filename) parse-input))

;; Part 1

(defn legal-next-pos [grid pos]
  (let [neighbors (u/four-neighbors pos)]
    (filter #(#{\. \S} (get-in grid %)) neighbors)))

(defn find-shelter-distances [grid start-pos]
  (loop [q (conj clojure.lang.PersistentQueue/EMPTY [0 start-pos])
         seen-positions #{}
         shelter-distances {}]
    (if (seq q)
      (let [[dist pos] (peek q)]
        (cond
          (seen-positions pos)
            (recur (pop q) seen-positions shelter-distances)
          (= \S (get-in grid pos))
            (recur (pop q) (conj seen-positions pos) (assoc shelter-distances pos dist))
          :else
            (let [candidates (legal-next-pos grid pos)]
              (recur
                (into (pop q) (for [s candidates] [(inc dist) s]))
                (conj seen-positions pos)
                shelter-distances))))
      shelter-distances)))

(defn solve-grid [grid]
  (let [rows (count grid)
        cols (count (first grid))
        robots (filter #(= \@ (get-in grid %)) (for [i (range rows) j (range cols)] [i j]))
        distances (map (fn [x] (find-shelter-distances grid x)) robots)]
    (->> distances
         (map vals)
         (map first)
         (apply +))))

(defn solve []
  (apply * (map solve-grid input)))

(solve)

;; Part 2

(defn find-dists-from-goal [grid pos]
  (loop [q (conj clojure.lang.PersistentQueue/EMPTY [pos 0])
         dists {}]
    (if (seq q)
      (let [[n d] (peek q)
            neighbors (for [offset [[1 0] [-1 0] [0 1] [0 -1]]]
                        (if (#{\@ \. \S} (get-in grid (u/vector+ n offset)))
                          (u/vector+ n offset)
                          n))]
        (if (dists n)
          (recur (pop q) dists)
          (recur
            (into (pop q) (for [neighbor neighbors] [neighbor (inc d)]))
            (conj dists [n d]))))
      dists)))

(defn build-heuristic-fn [grid goal-positions]
  (let [fns (map #(find-dists-from-goal grid %) goal-positions)]
    (fn [positions]
      (apply max (map #(%1 %2) fns positions)))))

(defn solve-grid-2 [grid]
  (let [rows (count grid)
        cols (count (first grid))
        indexes (for [i (range rows) j (range cols)] [i j])
        start (vec (filter #(= \@ (get-in grid %)) indexes))
        goal (vec (filter #(= \S (get-in grid %)) indexes))
        goal? (fn [p] (= goal p))
        heuristic-fn (build-heuristic-fn grid goal)
        neighbors-fn (fn [p]
                       (mapv
                         (fn [offset]
                           (mapv #(if (#{\@ \. \S} (get-in grid (u/vector+ offset %)))
                                    (u/vector+ offset %)
                                    %)
                                 p))
                       [[1 0] [-1 0] [0 1] [0 -1]]))
        dist-fn (fn [p n] 1)]
    (u/a-star start goal? heuristic-fn neighbors-fn dist-fn)))

(defn solve-2 []
  (apply * (map solve-grid-2 input)))

(solve-2)
