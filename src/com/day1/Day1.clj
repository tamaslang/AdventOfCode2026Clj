(ns com.day1.Day1
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(defn nr-of-occurences-group [elements]
  (map (fn [[nr, occ]] [nr (count occ)]) (group-by identity elements)))

(defn nr-of-occurences-partition [elements]
  (map (juxt first count) (partition-by identity (sort elements))))

(defn multiply-3-compared-by [operator lines]
  (->>
   lines
   (map parse-long)
   (nr-of-occurences-group)
   (sort-by second operator)
   (take 3)
   (map first)
   (apply *)))

;;;;;;;;;;;;;;;;;;;
;      TESTS      ;
;;;;;;;;;;;;;;;;;;;

(deftest find-3-most-common
  (testing "Should find 3 most common and multiply")
  (is (= 186276 (multiply-3-compared-by > ["57",
                                           "57",
                                           "55",
                                           "57",
                                           "76",
                                           "78",
                                           "57",
                                           "45",
                                           "43",
                                           "78",
                                           "43",
                                           "76",
                                           "43",
                                           "78",
                                           "57",
                                           "45",
                                           "57",
                                           "76",
                                           "43",
                                           "43",
                                           "76"]))))

(def input-file (str/split-lines (slurp (io/resource "com/day1/input.txt"))))

(deftest find-3-most-common-for-input-file
  (testing "Should find 3 most common and multiply for input file")
  (is (= 329571312 (multiply-3-compared-by > input-file))))

(deftest find-3-least-common-for-input-file
  (testing "Should find 3 least common and multiply for input file")
  (is (= 158870400 (multiply-3-compared-by < input-file))))