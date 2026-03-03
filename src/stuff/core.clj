(ns stuff.core
  (:require [clojure.java.io :as io])
  (:gen-class))

(defn file->vec [path]
  (with-open [rdr (io/reader path)]
    (->> (line-seq rdr)
         (mapv vec))))

(defn subvec-1d
  [v row h]
  (let [row (if (neg? row) 0 row)]
    (if (> row (count v))
      []
      (if (> (+ row h) (count v))
        (subvec v row)
        (subvec v row (+ row h))))))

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
  "
   Outputs all valid starting coordinates of an invader.
   We cover tthe edge cases where an invader is partially
   present in the radar at the edges.
   So the coordinates can start from negative
  "
  [radar invader]
  (let [[radar-width radar-height] (dims radar)
        [width height]             (dims invader)]
    (for [x (range (- 1 width) radar-width) 
          y (range (- 1 height) radar-height)]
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
              (let [overlap-h (- height (max 0 (- y)))
                    overlap-w (- width  (max 0 (- x)))]
                (if (and (pos? overlap-h)
                         (pos? overlap-w))
                  (let [area            (subvec-2d radar y overlap-h x overlap-w)
                        clipped-invader (subvec-2d invader
                                                   (if (neg? y)
                                                     (- y)
                                                     0)
                                                   overlap-h
                                                   (if (neg? x)
                                                     (- x)
                                                     0)
                                                   overlap-w)
                        similarity      (vec-similarity area clipped-invader)]
                    (if (>= similarity threshold)
                      (conj acc [x y])
                      acc))
                  acc)))
            []
            (all-valid-starting-coords radar invader))))

(defn -main
  [& args]
  (if (< (count args) 3)
    (println "Please provide a radar, a threshold and at least one invader")
    (let [radar-path (first args)
          radar      (file->vec radar-path)
          threshold  (parse-double (second args))
          invaders   (rest (rest args))]
      (if (not (<= 0.0 threshold 1.0))
        (println (format "Invalid threshold given: %s" threshold))
        (doseq [invader-path invaders
                :let [invader      (file->vec invader-path)
                      match-coords (find-invader radar invader threshold)]]
          (println (format "Results for %s:" invader-path))
          (println (format "Found %s match(es) at: %s"
                           (count match-coords) match-coords))
          (println "\n====================\n"))))))
