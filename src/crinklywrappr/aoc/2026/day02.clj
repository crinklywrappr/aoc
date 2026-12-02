(ns crinklywrappr.aoc.2026.day02
  (:require [clojure.java.io :as io]
            [crinklywrappr.aoc.util :as util]))

(def file (io/resource "2026/day02.txt"))

(def tape (map vector (range) (cycle "roygbv")))

(def distances
  (->>
   (for [[x a] (take 6 tape)
         [y b] (take 6 (drop (inc x) tape))]
     [[a b] (- y x)])
   (into {})))

;; by not holding onto the head, this is no more expensive than math.
(defn advance [[[_ wpt] :as tp] instr]
  (drop (get distances [wpt instr]) tp))

(defn part1 []
  (with-open [rdr (io/reader file)]
    (ffirst (reduce advance tape (util/char-seq rdr)))))

(defn cmp-waypoints [prev]
  (fn [a b]
    (let [d1 (get distances [prev a])
          d2 (get distances [prev b])]
      (cond
        (> d1 d2) -1
        (< d1 d2) 1
        :else 0))))

;; sort-by appears to be in a hot-loop, but the loop runs *at most* 6 iterations.
(defn part2 []
  (with-open [rdr (io/reader file)]
    (loop [out 0 prev \r in (frequencies (util/char-seq rdr))]
      (if (empty? in)
        out
        (let [[[nxt cnt] & xs] (sort-by key (cmp-waypoints prev) in)]
          (recur (+ out (get distances [prev nxt]) (* 6 (dec cnt))) nxt xs))))))
