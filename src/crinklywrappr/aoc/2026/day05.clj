(ns crinklywrappr.aoc.2026.day05
  (:require [crinklywrappr.aoc.util :as util]
            [clojure.java.io :as io]
            [clojure.math :as math]
            [clojure.string :as sg]
            [clojure.zip :as z]))

(def file (io/resource "2026/day05.txt"))

(defprotocol Button
  (press [_ n]))

(defn magnitude [n]
  (inc (math/floor (math/log10 n))))

(defn guard-length [old new]
  (if (> (magnitude new) 4)
    old
    new))

(defrecord Octal []
  Button
  (press [_ n]
    (->> (Long/toOctalString n)
         parse-long
         (guard-length n))))

(defrecord Bksp []
  Button
  (press [_ n]
    (let [s (str n)]
      (cond
        (== (count s) 1) 0
        :else (parse-long (subs s 0 (dec (count s))))))))

(defrecord Nat [x]
  Button
  (press [_ n]
    (->> (+ (* n 10) x)
         (guard-length n))))

(defrecord Substitute [from to]
  Button
  (press [_ n] (parse-long (sg/replace (str n) from to))))

(defrecord Div [x]
  Button
  (press [_ n] (quot n x)))

(defrecord Mult [x]
  Button
  (press [_ n]
    (guard-length n (* n x))))

(defn button [s]
  (cond
    (= s "[oct]") (->Octal)
    (= s "[bksp]") (->Bksp)
    (sg/starts-with? s "[*") (->Mult (parse-long (re-find #"\d" s)))
    (sg/starts-with? s "[/") (->Div (parse-long (re-find #"\d" s)))
    (sg/includes? s "->") (apply ->Substitute (re-seq #"\d" s))
    :else (->Nat (parse-long (re-find #"\d" s)))))

(defn depth-zipper [iface max-depth]
  (letfn [(ready-press [{:keys [depth display]}]
            (fn make-child [button]
              (let [new-display (press button display)]
                (when (not= new-display display)
                  {:depth (inc depth)
                   :display new-display}))))]
    (z/zipper
     (fn branch? [{:keys [depth]}] (< depth max-depth))
     (fn children [{:keys [depth] :as node}]
       (when (< depth max-depth)
         (seq (keep (ready-press node) iface))))
     (constantly nil)
     {:depth 0 :display 0})))

(defn part1 []
  (with-open [rdr (util/delimiter-reader file :delimiter \space)]
    (let [interface (mapv button (util/token-seq rdr))]
      (loop [xs #{} zipper (depth-zipper interface 3)]
        (if (z/end? zipper)
          (apply + xs)
          (let [{:keys [display]} (z/node zipper)]
            (recur (conj xs display) (z/next zipper))))))))

(defn exhaustive-zipper [iface]
  (let [priors (atom #{0})
        ready-press (fn [display]
                      (fn make-child [button]
                        (let [new-display (press button display)]
                          (when (not (contains? @priors new-display))
                            (swap! priors conj new-display)
                            new-display))))]
    (z/zipper
     (constantly true)
     (fn children [node]
       (seq (keep (ready-press node) iface)))
     (constantly nil)
     0)))

(defn part2 []
  (with-open [rdr (util/delimiter-reader file :delimiter \space)]
    (let [interface (mapv button (util/token-seq rdr))]
      (loop [tot 0 zipper (exhaustive-zipper interface)]
        (if (z/end? zipper)
          tot
          (let [display (z/node zipper)]
            (recur (+ tot display) (z/next zipper))))))))
