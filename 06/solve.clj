(ns advent.2026.6
  (:require
    [clojure.string :as s]
    [clojure.math.combinatorics :as combo]
    [util :as u]))

;; Input

(def input-filename "input.dat")

(defn parse-line [i]
  (let [[source dests-string] (s/split i #"-")
        dests (s/split dests-string #",")]
    [(parse-long source) (map parse-long dests)]))

(defn parse-input [i]
  "Parse input into list of [x y] pairs, where x is the source and y is a list of
  reachable destinations."
  (->> (s/split-lines i) (map parse-line)))

(def input (->> (slurp input-filename) parse-input))

;; Part 1

(defn link-pairs [[f r]]
  (for [x r] [[f x] [x f]]))

(def adjacency-map
  "Computes map of nodes to set of adjacent nodes, including both forward and backward links."
  (let [links (apply concat (mapcat link-pairs input))]
    (reduce (fn [m [x y]] (if (m x) (update m x #(conj % y)) (conj m [x #{y}]))) {} links)))

(defn compute-distances [start-node]
  "Computes Manhattan distances from start-node to all destination nodes using BFS."
  (loop [q (conj clojure.lang.PersistentQueue/EMPTY [0 start-node])
         result {}]
    (if (seq q)
      (let [[dist node] (peek q)
            adjacent-nodes (adjacency-map node)]
        (if (result node)
          (recur (pop q) result)
          (recur (into (pop q) (for [a adjacent-nodes] [(inc dist) a]))
                 (conj result [node dist]))))
      result)))

(def corners (map first (filter (fn [[k v]] (= 2 (count v))) adjacency-map)))
(def corner-dists (map compute-distances corners))

(defn solve []
  "Find all 4 corners by looking for nodes with only 2 adjacencies. Compute distances
  to all nodes from corners. The center is equidistant from all corners."
  (let [nodes (keys adjacency-map)
        [c1-dists c2-dists c3-dists c4-dists] corner-dists]
    (first
      (filter (fn [x] (= (c1-dists x) (c2-dists x) (c3-dists x) (c4-dists x))) nodes))))

(solve)

;; Part 2

(defn get-offset-vector [n1 n2]
  "Compute change in distances to all 4 corners when moving from n1 to n2."
  (u/vector- ((apply juxt corner-dists) n2) ((apply juxt corner-dists) n1)))

(defn get-offset [assignment n1 n2]
  "Given an assignment of corners to one of [1 1] [-1 -1] [-1 1] [1 -1], compute the actual
  x,y offset from n1 to n2."
  (map #(quot % 4) (u/matrix-multiply (get-offset-vector n1 n2) assignment)))

(def one-position   [47 30])
(def two-position   [29 59])
(def three-position [56 35])

(defn compute-positions [assignment]
  "Given an assignment of corners to one of [1 1] [-1 -1] [-1 1] [1 -1] and starting from
   node 1 and its known position, compute the implied positions of all other nodes using BFS."
  (loop [q (conj clojure.lang.PersistentQueue/EMPTY [one-position 1])
           result {}]
      (if (seq q)
        (let [[pos node] (peek q)
              adjacent-nodes (adjacency-map node)]
          (if (result node)
            (recur (pop q) result)
            (recur
              (into (pop q) (for [a adjacent-nodes] [(u/vector+ pos (get-offset assignment node a)) a]))
              (conj result [node pos]))))
        result)))

(defn solve-2 []
  "For all possible assignments of corners to one of [1 1] [-1 -1] [-1 1] [1 -1], find the
   assignment that results in correct positions for nodes 1, 2 and 3. When we find the correct
   one, look up the position for node 2026."
  (loop [xs (combo/permutations [[1 1] [-1 -1] [-1 1] [1 -1]])]
    (if (seq xs)
      (let [a (first xs)
            positions (compute-positions a)]
        (if (and (= (positions 2) two-position) (= (positions 3) three-position))
          (positions 2026)
          (recur (rest xs))))
      nil)))

(solve-2)
