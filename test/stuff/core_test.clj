(ns stuff.core-test
  (:require [clojure.test :refer :all]
            [stuff.core :as sut]))

(deftest read-file-test
  (testing "Read a file into a 2d vec"
    (is (= [[\1 \1 \1]
            [\0 \0 \0]]
           (sut/file->vec "./test/sample_1.radar")))))
