(ns stuff.core
  (:require [clojure.java.io :as io])
  (:gen-class))

(defn file->vec [path]
  (with-open [rdr (io/reader path)]
    (->> (line-seq rdr)
         (mapv vec))))

(defn subvec-1d
  [v column width]
  (if (> (+ column width) (count v))
    (subvec v column)
    (subvec v column (+ column width))))

(defn subvec-2d
  [v row height column width]
  (mapv (fn [r]
          (subvec-1d r column width))
        (subvec-1d v row height)))

(defn total-equal-cells
  [x y]
  (->> (map (fn [a b]
              (map (fn [c1 c2]
                     (if (= c1 c2) 1 0))
                   a
                   b))
            x
            y)
       flatten
       (reduce + 0)))

(defn vec-similarity [x y]
  (let [total (reduce + 0 (map count x))
        equals (total-equal-cells x y)]
    (float (/ equals total))))

(defn dims [vec-2d]
  [(count (first vec-2d))
   (count vec-2d)])

(defn all-valid-starting-coords
  [radar invader]
  (let [[radar-width radar-height] (dims radar)
        [width height]             (dims invader)
        [left right]               [0 (inc (- radar-width width))]
        [up down]                  [0 (inc (- radar-height height))]]
    (for [x (range left right)
          y (range up down)]
      [x y])))

(defn find-invader
  "
   Given a radar and an invader (2D vectors)
   compute all possible starting coordinates
   of invaders found in the radar, based on 
   computed similarity that is above a given threshold.
   The computation is brute force here:
    Generate all possible starting coordinates
    and compute similarity score for each 
    and keep the ones satisfying the threshold
    inequality
  "
  [radar invader threshold]
  (let [[width height] (dims invader)]
    (reduce (fn [acc [x y]]
              (let [area       (subvec-2d radar y height x width)
                    similarity (vec-similarity area invader)]
                (if (>= similarity threshold)
                  (conj acc [x y])
                  acc)))
            []
            (all-valid-starting-coords radar invader))))

(defn -main
  "I don't do a whole lot ... yet."
  [& args]
  (println "Hello, World!"))
