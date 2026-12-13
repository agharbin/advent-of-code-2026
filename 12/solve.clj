(ns advent.2026.12
  (:require
    [clojure.string :as s]
    [util :as u]))

;; Input

(def input-filename "input.dat")

(defn parse-maps [s]
  (let [[label recursive-str mundane-str] (s/split s #"\n\n")
        map-name (first (second (re-matches #"Room \"(\w)\":" label)))
        recursive (mapv vec (s/split recursive-str #"\n"))
        mundane (mapv vec (s/split mundane-str #"\n"))]
    [map-name {:recursive recursive :mundane mundane}])) 

(defn parse-input [s]
  (let [maps (s/split s #"\n\n\n")]
    (into {} (map parse-maps maps))))

(def input (->> (slurp input-filename) parse-input))

;; Part 1

;; Solver functions for initial "mundane" level. DFS through the grid to find door-to-door paths

(defn legal-neighbors [grid pos]
  "Find all neighboring squares in the mundane grid that is a legal move destination."
  (filter #(= \. (get-in grid %)) (u/four-neighbors pos)))

(defn door? [grid pos]
  "Determines whether an open floor square is on the edge of the grid, and therefore a door."
  (let [[r c] pos
        rows (count grid)
        cols (count (first grid))]
    (and (= \. (get-in grid pos))
         (or (zero? r) (= r (dec rows)) (zero? c) (= c (dec cols))))))

(defn calc-door-to-door-dists [grid start-pos]
  "DFS through the mundane grid to find door-to-door distances. Returns map of [r c] => dist"
  (loop [q (conj clojure.lang.PersistentQueue/EMPTY [0 start-pos])
         seen-positions #{}
         edge-positions {}]
    (if (seq q)
      (let [[dist pos] (peek q)]
        (if (seen-positions pos)
          (recur (pop q) seen-positions edge-positions)
          (let [candidates (legal-neighbors grid pos)]
            (recur
              (into (pop q) (for [p candidates] [(inc dist) p]))
              (conj seen-positions pos)
              (if (and (door? grid pos) (not= start-pos pos)) (assoc edge-positions pos dist) edge-positions)))))
      edge-positions)))

(defn grid-indexes [grid]
  "Compute all possible positions within the grid."
  (let [rows (count grid)
        cols (count (first grid))]
    (for [r (range rows) c (range cols)] [r c])))

(defn all-pairs-paths [grid]
  "Compute the door-to-door-dists for all doors in this grid. Returns {[r c] => {[r' c'] => dist}}"
  (let [doors (filter (partial door? grid) (grid-indexes grid))]
    (->> (for [d doors] [d (calc-door-to-door-dists grid d)])
         (filter (fn [[k v]] (not (empty? v))))
         (into {}))))

(defn to-edge [grid [r c]]
  "Converts from door coordinates in [r c] space to top/bottom/left/right labels"
  (let [rows (count grid)]
    (cond
      (= r 0) :top
      (= c 0) :left
      (= r (dec rows)) :bottom
      :else :right)))

(defn coords-to-edges [grid distances]
  "Converts distance maps from [r c] coordinate terms to edge label terms. {[r c] => {[r' c'] => dist}} to
  {:side => {:side' dist}}"
  (into {}
    (for [[k v] distances]
      [(to-edge grid k) (into {} (for [[k' v'] v] [(to-edge grid k') v']))])))

;; Solver functions for all "recursive" levels above the mundane level. Works by DFSing using
;; distance maps built at lower levels.

(defn calc-adjacent [grid distances [pos side]]
  "Find legal negighbor moves for DFS. Can move to other dies within a grid if distances exist.
  Can move toward the neighboring grid if it wouldn't put us off the edge of the map."
  (let [rows (count grid)
        cols (count (first grid))
        [r c] pos]
    (cond-> (for [[k v] (distances side)] [[pos k] v])
            (and (= :top side) (< 0 r)) (conj [[(u/vector+ pos [-1 0]) :bottom] 1])
            (and (= :bottom side) (< r (dec rows))) (conj [[(u/vector+ pos [1 0]) :top] 1])
            (and (= :left side) (< 0 c)) (conj [[(u/vector+ pos [0 -1]) :right] 1])
            (and (= :right side) (< c (dec cols))) (conj [[(u/vector+ pos [0 1]) :left] 1]))))

(defn calc-grid-entrances [grid]
  "Find all entrances/exits from a grid. Exploits the fact that the only reachable entrances/exits
  are at the center of each dimension in the problem input."
  (let [rows (count grid)
        half-rows (quot rows 2)
        cols (count (first grid))
        half-cols (quot cols 2)]
    #{[[0 half-cols] :top]
      [[(dec rows) half-cols] :bottom]
      [[half-rows 0] :left]
      [[half-rows (dec cols)] :right]}))

(defn calc-distances [label level distances start-state]
  "Use DFS to find distances at recursion level n using distances computed at level n-1."
  (let [grid (get-in input [label :recursive])
        goals (calc-grid-entrances grid)]
    (loop [q (conj clojure.lang.PersistentQueue/EMPTY [0 start-state])
           seen-states #{}
           found-goals {}]
        (if (seq q)
          (let [[dist state] (peek q)]
            (if (seen-states state)
              (recur (pop q) seen-states found-goals)
              (let [candidates
                    (calc-adjacent grid (get-in distances [(dec level) (get-in grid (first state))]) state)]
                (recur
                  (into (pop q) (for [[s cost] candidates] [(+ dist cost) s]))
                  (conj seen-states state)
                  (if (goals state) (assoc found-goals state dist) found-goals)))))
          (->> found-goals
               (map (fn [[k v]] [(second k) v]))
               (filter (fn [[k v]] (pos? v)))
               (into {}))))))

(defn solve []
  "Compute the final solution by iteratively finding distances maps for recursion level n. Begin by
  using a separate DFS to find distance maps at the mundane level to initialize the result set."
  (let [mundane (into {}
                      (map (fn [[k v]] (let [g (:mundane v)] [k (coords-to-edges g (all-pairs-paths g))]))
                           input))
        level-distances [mundane {} {} {} {} {} {} {}] ]
    (loop [n 1
           xs (keys input)
           distances level-distances]
      (cond
        (= n 10) distances
        (seq xs)
          (let [label (first xs)
                grid (get-in input [label :recursive])
                entrances (calc-grid-entrances grid)
                dists (->> entrances
                           (map (fn [e] [(second e) (calc-distances label n distances e)]))
                           (filter (fn [[k v]] (pos? (count v))))
                           (into {}))]
            (recur n (rest xs) (update distances n #(assoc % label dists))))
        :else (recur (inc n) (keys input) distances)))))
    
(get-in (solve) [9 \T :left :right])
