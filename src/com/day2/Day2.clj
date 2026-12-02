(ns com.day2.Day2
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def waypoints "roygbv")
(def order-of-instructions "rvbgyo")
(def input-file-program (slurp (io/resource "com/day2/input.txt")))

(defn find-distance [program]
  (last (reduce (fn [[curr-index, distance], next-instruction]
                  (let
                    [next-index (str/index-of waypoints next-instruction)
                     *distance (if (> next-index curr-index) (- next-index curr-index) (+ (- 6 curr-index) next-index))] ; support rotation with arithmetics
                    [next-index (+ distance *distance)]))
                [0 0]
                program
                ))
  )

(defn sort-by-order [program order]
  (->> program
       (sort-by #(str/index-of order %))
       (apply str)))

(deftest find-distance-test-1
  (testing "Should find distance for program")
  (is (= 16 (find-distance "obbvb"))))

(deftest find-distance-test-2
  (testing "Should find distance for program")
  (is (= 11 (find-distance "roygbv"))))

(deftest find-distance-test-3
  (testing "Should find distance for program")
  (is (= 30 (find-distance "vbgyor"))))

(deftest find-distance-test-4
  (testing "Should find distance for program")
  (is (= 35 (find-distance "vvvvvv"))))

(deftest find-distance-test-for-input-file
  (testing "Should find distance for program in input file")
  (is (= 3582 (find-distance input-file-program))))

(deftest find-distance-test-for-input-file-rearranged
  (testing "Should find distance for program rearranged")
  (is (= 5695 (find-distance (sort-by-order input-file-program order-of-instructions)))))

