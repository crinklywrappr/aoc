(ns crinklywrappr.aoc.2026.day01
  (:require [clojure.java.io :as io]
            [crinklywrappr.aoc.util :as util]
            [clojure.data.priority-map :as pm]))

(def file (io/resource "2026/day01.txt"))

(defn find-3 [cmp]
  (with-open [rdr (io/reader file)]
    (->> (into (pm/priority-map-by cmp)
               (util/freqs identity)
               (line-seq rdr))
         (take 3)
         (transduce
          (map (comp parse-long key)) *))))

(defn part1 []
  (find-3 >))

(defn part2 []
  (find-3 <))
