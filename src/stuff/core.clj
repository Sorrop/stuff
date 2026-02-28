(ns stuff.core
  (:require [clojure.java.io :as io])
  (:gen-class))

(defn file->vec [path]
  (with-open [rdr (io/reader path)]
    (->> (line-seq rdr)
         (mapv vec))))


(defn -main
  "I don't do a whole lot ... yet."
  [& args]
  (println "Hello, World!"))
