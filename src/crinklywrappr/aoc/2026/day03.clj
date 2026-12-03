(ns crinklywrappr.aoc.2026.day03
  (:require [clojure.java.io :as io]
            [crinklywrappr.aoc.util :as util]
            [clojure.data.priority-map :as pm]))

(def file (io/resource "2026/day03.txt"))

(defn line->map [line-no line]
  (let [xs (into [] (util/string-indices "#" line))]
    (when (> (count xs) 1)
      {:line line-no
       :cutoff (+ line-no (- (last xs) (first xs)))
       :pairs (set
               (for [[i a] (map-indexed vector (butlast xs))
                     b (drop (inc i) xs)]
                 [a b]))})))

(defn square? [line priors]
  (fn [tot [x y]]
    (if (get-in priors [(- line (- y x)) :pairs [x y]])
      (inc tot)
      tot)))

(defn count-squares [priors {:keys [line pairs]}]
  (reduce (square? line priors) 0 pairs))

(defn cutoff [line]
  (fn [a b]
    (let [{:keys [cutoff]} (get a b)]
      (if (>= line cutoff)
        (dissoc a b)
        (reduced a)))))

(defn sum-squares [[tot priors] {:keys [line] :as b}]
  [(+ tot (count-squares priors b))
   (-> (reduce (cutoff line) priors (keys priors))
       (assoc line (dissoc b :line)))])

(defn part1 []
  (with-open [rdr (io/reader file)]
    (transduce
     (keep-indexed line->map)
     (completing sum-squares first)
     [0 (pm/priority-map-keyfn-by :cutoff <)]
     (line-seq rdr))))

(defn line->idxs [line-no line]
  (when-let [xs (seq (util/string-indices "#" line))]
    (map vector (repeatedly (constantly line-no)) xs)))

(defn part2 []
  (with-open [rdr (io/reader file)]
    (let [xf (comp (keep-indexed line->idxs)
                   (mapcat identity))
          xs (into #{} xf (line-seq rdr))]
      (->>
       (for [[i [x1 y1 :as p1]] (map-indexed vector (butlast xs))
             [x2 y2 :as p2] (drop (inc i) xs)
             :let [dx (- x2 x1) dy (- y2 y1)
                   p3 [(- x2 dy) (+ y2 dx)]
                   p4 [(- x1 dy) (+ y1 dx)]
                   p5 [(+ x2 dy) (- y2 dx)]
                   p6 [(+ x1 dy) (- y1 dx)]
                   b1 (and (contains? xs p3)
                           (contains? xs p4))
                   b2 (and (contains? xs p5)
                           (contains? xs p6))]
             :when (or b1 b2)]
         (cond
           (and b1 b2) [#{p1 p2 p3 p4}
                        #{p1 p2 p5 p6}]
           b1 [#{p1 p2 p3 p4}]
           b2 [#{p1 p2 p5 p6}]))
       (mapcat identity)
       distinct count))))

