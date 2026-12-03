(ns com.day3.Day3
  (:require [clojure.java.io :as io]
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
   (= (matrix->get-xy forest [(+ x d) (+ y d)]) \#)))

(defn find-squares-from-pos [forest [x y]]
  (let
   [max-distance (- (count forest) (max x y))
    valid-distances (range 1 max-distance)]
    (->>
     valid-distances
     (map #(is-square forest [x y] %))
     (filter true?)
     count)))

(defn find-squares [data]
  (let
   [forest (create-matrix data)
    dimension (count forest)]
    (reduce (fn [found, iteration]
              (let
               [pos [(mod iteration dimension) (int (Math/floor (/ iteration dimension)))]]
                (+ found (find-squares-from-pos forest pos))))
            0
            (range 0 (* dimension dimension)))))
; TASK2

(def distance->steps
  "Mapping a distance to all possible steps to directions, like distance 4 will be mapped to
  ([4 0] [3 1] [2 2] [1 3])
  so you can find squares going in case of [4 0] 4 forward and 0 right"
  (memoize
    (fn [d]
      (mapv (fn [x] [(- d x) x]) (range d)))))

(defn step->directions
  "map the step to a new direction on how to reach the next corner
  list's first element is [0 0] as to reach the first element you don't need to move"
  [[mx my]]
  [[0 0] [mx my] [(* -1 my) mx] [(* -1 mx) (* -1 my)]])

(defn directions->vertices [[x y] directions]
  (rest (reductions #(mapv + %1 %2) [x y] directions)))

(defn vertices->all-on-tree [forest vertices]
  (every? #(= (matrix->get-xy forest %) \#) vertices))

(defn is-rotated-square [forest [x y] [mx my]]
  ;; [x y] is already verified to be \#; short-circuits on the first miss
  (and (= (matrix->get-xy forest [(+ x mx) (+ y my)]) \#)
       (= (matrix->get-xy forest [(+ x (- mx my)) (+ y mx my)]) \#)
       (= (matrix->get-xy forest [(- x my) (+ y mx)]) \#)))

(defn all-corners-in-bounds?
  "Checks whether all 4 corners of a rotated square starting at [x y]
  with step [mx my] stay within the [0, dim) grid boundaries."
  [dim [x y] [mx my]]
  (and (<= my x)              ;; leftmost corner (x - my >= 0)
       (< (+ x mx) dim)))     ;; rightmost corner (x + mx < dim)

(defn check-for-all-rotation-from-pos [forest [x y]]
  (let [dim   (count forest)
        max-d (- dim y)] ;; bottommost corner reaches y + mx + my = y + d
    (->> (range 1 max-d)
         (mapcat distance->steps)
         (filter (partial all-corners-in-bounds? dim [x y]))
         (filter #(is-rotated-square forest [x y] %))
         count)))

(defn find-squares-from-pos-task-2 [forest [x y]]
  (if
   (not= (matrix->get-xy forest [x y]) \#) 0 (check-for-all-rotation-from-pos forest [x y]); optimise by returning early
   ))

(defn find-squares-task-2 [data]
  (let
   [forest (create-matrix data)
    dimension (count forest)]
    (reduce (fn [found, iteration]
              (let
               [pos [(mod iteration dimension) (int (Math/floor (/ iteration dimension)))]]
                (+ found (find-squares-from-pos-task-2 forest pos))))
             0
            (range 0 (* dimension dimension)))
    )
  )

;
; TESTING
;
(deftest test-find-square-for-example-with-5-squares
  (testing "testing find square for example"
    (is (= 5 (find-squares (create-matrix example-forest-5-squares))))))

(deftest test-find-square-for-input-file
  (testing "testing find square for input file"
    (is (= 283 (find-squares (create-matrix input-file-grid))))))

; TASk2
(def example-rotation-1-square-a ["#...#"
                                  "....."
                                  "....."
                                  "....."
                                  "#...#"])

(def example-rotation-1-square-b [".#..."
                                  "....#"
                                  "....."
                                  "#...."
                                  "...#."])

(def example-rotation-1-square-c ["..#.."
                                  "....."
                                  "#...#"
                                  "....."
                                  "..#.."])

(def example-rotation-1-square-d ["....#.."
                                  "......."
                                  "#......"
                                  "......."
                                  "......#"
                                  "......."
                                  "..#...."])

(deftest test-find-square-with-rotate-1-square-examples
  (testing "find-square with rotate for 1 square example"
    (is (= 1 (find-squares-task-2 (create-matrix example-rotation-1-square-a))))
    (is (= 1 (find-squares-task-2 (create-matrix example-rotation-1-square-b))))
    (is (= 1 (find-squares-task-2 (create-matrix example-rotation-1-square-c))))
    (is (= 1 (find-squares-task-2 (create-matrix example-rotation-1-square-d))))))

(def example-rotation-5-square-a ["#.###"
                                  ".##.#"
                                  "##.##"
                                  ".#.#."
                                  ".##.#"])

(deftest test-find-square-with-rotate-5
  (testing "find-square with rotate for example"
    (is (= 5 (find-squares-task-2 (create-matrix example-rotation-5-square-a))))))

(def example-rotation-6-square-a ["#..#..#"
                                  "......."
                                  "......."
                                  "#..#..#"
                                  "......."
                                  "......."
                                  "#..#..#"
                                  "..#...."])

(deftest test-find-square-with-rotate-6
  (testing "find-square with rotate for example"
    (is (= 6 (find-squares-task-2 (create-matrix example-rotation-6-square-a))))))

(def example-rotation-196-square ["#######"
                                  "#######"
                                  "#######"
                                  "#######"
                                  "#######"
                                  "#######"
                                  "#######"])
(deftest test-find-square-with-rotate-196
  (testing "find-square with rotate for example"
    (is (= 196 (find-squares-task-2 (create-matrix example-rotation-196-square))))))

(deftest test-find-square-with-rotate-input-file
  (testing "find-square with rotate for input-file"
    (is (= 947 (find-squares-task-2 (create-matrix input-file-grid))))))