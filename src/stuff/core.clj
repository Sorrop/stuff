(ns stuff.core
  (:require [clojure.java.io :as io])
  (:gen-class))

(defn file->vec [path]
  (with-open [rdr (io/reader path)]
    (->> (line-seq rdr)
         (mapv vec))))

(defn subvec-1d
  [v column width]
  (subvec v column (+ column width)))

(defn subvec-2d
  [v row height column width]
  (mapv (fn [r]
          (subvec-1d r column width))
        (subvec-1d v row height)))

(defn -main
  "I don't do a whole lot ... yet."
  [& args]
  (println "Hello, World!"))
