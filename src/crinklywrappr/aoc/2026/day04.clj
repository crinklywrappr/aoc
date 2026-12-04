(ns crinklywrappr.aoc.2026.day04
  (:require [clojure.string :as sg]
            [clojure.java.io :as io]))

(def file (io/resource "2026/day04.txt"))

(defn partition-seq [word]
  (for [i (range 1 (inc (count word)))]
    [i (partition i i (repeat \?) word)]))

(defn compatible? [& xs]
  (let [charset (set xs)
        num-uniques (count charset)]
    (or (== num-uniques 1)
        (and (== num-uniques 2)
             (contains? charset \?)))))

(defn valid-instr-len? [[i periods]]
  (when (every? true? (apply map compatible? periods)) i))

(defn find-instruction-length [word]
  (some valid-instr-len? (partition-seq word)))

(defn part1 []
  (with-open [rdr (io/reader file)]
    (-> (map find-instruction-length)
        (transduce + (line-seq rdr)))))

(defn part2 []
  (with-open [rdr (io/reader file)]
    (find-instruction-length
     (sg/join (line-seq rdr)))))
