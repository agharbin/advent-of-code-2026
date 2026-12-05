(ns advent.2026.5
  (:require
    [clojure.string :as s]
    [clojure.core.match :as m]))

;; Input

(def input-filename "input.dat")

(defn strip-brackets [s]
  (let [length (count s)]
    (subs s 1 (dec length))))

(def raw-input
  (let [strings (-> (slurp input-filename) (s/trim) (s/split #" "))]
    (map strip-brackets strings)))

(def input-regex #"(\*|\/)?(\d+)(->)?(\d+)?|oct|bksp")

(defn parse-input [s]
  (m/match (re-matches input-regex s)
    ["oct" _ _ _ _]  :oct
    ["bksp" _ _ _ _] :bksp
    [_ "*" n _ _]    [:mult n]
    [_ "/" n _ _]    [:div n]
    [_ _ n "->" m]   [:swap n m]
    [_ _ n _ _]      [:append n]))

(def input (map parse-input raw-input))

;; Part 1

(defn next-state [s instruction]
  (m/match instruction
    :oct (format "%o" (parse-long s))
    :bksp (let [result (subs s 0 (dec (count s)))] (if (= result "") "0" result))
    [:mult n] (str (* (parse-long n) (parse-long s)))
    [:div n] (str (quot (parse-long s) (parse-long n)))
    [:swap n m] (s/replace s n m)
    [:append n] (if (= "0" s) n (str s n))))

(defn solve []
  (loop [q (conj clojure.lang.PersistentQueue/EMPTY [0 "0"])
         goal-states #{}]
    (if (seq q)
      (let [[dist state] (peek q)]
        (if (= 3 dist)
          (recur (pop q) (conj goal-states state))
          (let [candidates (map #(next-state state %) input)]
            (recur
              (into (pop q) (for [s candidates] [(inc dist) s]))
              goal-states))))
      (apply + (map parse-long goal-states)))))

(solve)

;; Part 2

(defn next-state-2 [s instruction]
  (let [result (m/match instruction
                 :oct (format "%o" (parse-long s))
                 :bksp (let [result (subs s 0 (dec (count s)))] (if (= result "") "0" result))
                 [:mult n] (str (* (parse-long n) (parse-long s)))
                 [:div n] (str (quot (parse-long s) (parse-long n)))
                 [:swap n m] (s/replace s n m)
                 [:append n] (if (= "0" s) n (str s n)))]
    (if (< 9999 (parse-long result))
      s
      result)))

(defn solve-2 []
  (loop [q (conj clojure.lang.PersistentQueue/EMPTY "0")
         seen-states #{}]
    (if (seq q)
      (let [state (peek q)]
        (if (seen-states state)
          (recur (pop q) seen-states)
          (let [next-states (map #(next-state-2 state %) input)]
            (recur (into (pop q) next-states) (conj seen-states state)))))
      (apply + (map parse-long seen-states)))))

(solve-2)
