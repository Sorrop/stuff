(ns stuff.core-test
  (:require [clojure.test :refer :all]
            [stuff.core :as sut]))

(deftest read-file-test
  (testing "Read a file into a 2d vec"
    (is (= [[\1 \1 \1]
            [\0 \0 \0]]
           (sut/file->vec "./test/sample_1.radar")))))

(deftest subvec-test
  (testing "1D case"
    (is (= [2 3 4]
           (sut/subvec-1d [1 2 3 4] 1 3))))
  (testing "1D case - large width"
    (is (= [2 3 4]
           (sut/subvec-1d [1 2 3 4] 1 5))))
  (testing "2D case"
    (let [v [[1 2 3]
             [1 2 3]]]
      (is (= [[1 2]
              [1 2]]
             (sut/subvec-2d v 0 2 0 2))))))

(deftest similarity-test
  (let [x [[1 2 3]
           [1 2 3]]
        y [[1 2 3]
           [1 2 3]]
        z [[1 2 3]
           [3 4 5]]]
    (testing "Equal cells counting"
      (is (= 6 (sut/total-equal-cells x y)))
      (is (= 3 (sut/total-equal-cells x z))))

    (testing "Similarity computation"
      (is (= 1.0 (sut/vec-similarity x y)))
      (is (= 0.5 (sut/vec-similarity x z))))))

(deftest dims-test
  (let [x [[1 2 3]
           [1 2 3]]
        y [[1 2]
           [1 2]
           [1 2]]]
    (testing "Dimensions computation"
      (is (= [3 2]
             (sut/dims x)))
      (is (= [2 3]
             (sut/dims y))))))

(deftest starting-coords-test
  (let [radar [[1 0 1]
               [1 1 1]]
        invader [[1]
                 [1]]]
    (testing "Basic starting coordinates"
      (is (= [[0 -1] [0 0] [0 1]
              [1 -1] [1 0] [1 1]
              [2 -1] [2 0] [2 1]]
             (sut/all-valid-starting-coords radar invader))))))

(deftest find-invader-test
  (let [radar   [[1 0 1]
                 [1 1 1]]
        invader [[1]
                 [1]]]
    (testing "Basic case"
      (is (= [[0 -1] [0 0]  [0 1]
              [1 1]  [2 -1] [2 0]
              [2 1]]
             (sut/find-invader radar invader 0.9)))))

  (let [invader [[\a \b]
                 [\c \d]]
        radar   [[\c \d]]]
    (testing "Edge case - partial top"
      (is (= [[0 -1]]
             (sut/find-invader radar invader 0.9)))))

  (let [invader [[\a \b]
                 [\c \d]]
        radar   [[\a]
                 [\c]]]
    (testing "Edge case - partial right"
      (is (= [[0 0]]
             (sut/find-invader radar invader 0.9)))))

  (let [invader [[\a \b]
                 [\c \d]]
        radar   [[\e \e]
                 [\a \b]]]
    (testing "Edge case - partial bottom"
      (is (= [[0 1]] (sut/find-invader radar invader 0.9)))))

  (let [invader [[\a \b]
                 [\c \d]]
        radar   [[\b \e]
                 [\d \e]]]
    (testing "Edge case - partial left"
      (is (= [[-1 0]]
             (sut/find-invader radar invader 0.9))))))
