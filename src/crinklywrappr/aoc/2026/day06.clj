(ns crinklywrappr.aoc.2026.day06
  (:require [clojure.java.io]
            [crinklywrappr.aoc.graph :as g]
            [clojure.zip :as zip]))

(def file (io/resource "2026/day06.txt"))

(defrecord Node [light]
  g/INode
  (id [_] light))

(defrecord Edge [parent child]
  g/IEdge
  (parent [_] parent)
  (child [_] child))

(defrecord Path [graph distance]
  g/IPath
  (graph-at-node [_] graph))

(defn graph [links light]
  (g/graph
   (fn children [{:keys [light]}]
     (mapv ->Node (get links light)))
   (fn edges [a b]
     [(->Edge a b)])
   (fn make-path
     ([graph] (->Path graph 0))
     ([{:keys [distance]} graph _] (->Path graph (inc distance))))
   (fn path-comparator [{a :distance} {b :distance}]
     (cond
       (< a b) -1
       (> a b) 1
       :else 0))
   (->Node light)))

(defn parse [line]
  (re-seq #"\d+" line))

(defn pair [[a & xs]]
  (mapcat (fn [b] [[a b] [b a]]) xs))

(defn link
  ([] {})
  ([m [a b]]
   (update m a conj b))
  ([m]
   (mapv (partial graph m) (keys m))))

(defn distance [[_ path]]
  (:distance path))

(defn eccentricity [graph]
  (distance
   (apply max-key distance
          (g/dijkstra graph))))

(defn light [graph]
  (parse-long (:light (zip/node graph))))

(defn part1 []
  (with-open [rdr (io/reader file)]
    (as-> (comp (map parse)
                (mapcat pair)) $
      (transduce $ link (line-seq rdr))
      (apply min-key eccentricity $)
      (light $))))
