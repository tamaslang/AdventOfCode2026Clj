(ns com.day3.Day3
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))


(def example-forest-5-squares ["#.#.#"
                       "....."
                       "#.#.#"
                       "....."
                       "#.#.#"])

(def input-file-grid (str/split-lines (slurp (io/resource "com/day3/input.txt"))))

(defn is-square [forest [x y] d]
  (and
    (= (matrix->get-xy forest [x y]) \#)
    (= (matrix->get-xy forest [(+ x d) y]) \#)
    (= (matrix->get-xy forest [x (+ y d)]) \#)
    (= (matrix->get-xy forest [(+ x d) (+ y d)]) \#)
  )
)

(defn find-squares-from-pos [forest [x y]]
  (let
    [max-distance (- (count forest) (max x y))
     valid-distances (range 1 max-distance)]
    (->>
      valid-distances
      (map  #(is-square forest [x y] %))
      (filter true?)
      count
      )
    )
)

(defn find-squares [data]
  (let
    [forest (create-matrix data)
     dimension (count forest)]
    (reduce (fn [found, iteration]
              (let
                [pos [(mod iteration dimension) (int (Math/floor (/ iteration dimension)))]]
                (+ found (find-squares-from-pos forest pos))
                ))
            0
            (range 0 (* dimension dimension)))))


(deftest test-is-square-for-example-with-5-squares
  (testing "testing-is-square"
    (is (= 5 (find-squares (create-matrix example-forest-5-squares))))))

(deftest test-is-square-for-input-file
  (testing "testing-is-square"
    (is (= 5 (find-squares (create-matrix input-file-grid))))))