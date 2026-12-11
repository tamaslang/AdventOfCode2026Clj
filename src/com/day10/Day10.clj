(ns com.day10.Day10
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def example-grid
  ["###################"
   "#@#...#@....#@....#"
   "#.#.#.#.###.#.#####"
   "#...#.#.#.#.#.#...#"
   "#.#####.#.#.#.#.#.#"
   "#....S#...#S#...#S#"
   "###################"])

(defn dfs
  "Generic depth-first search.
   - start: initial state
   - goal?: predicate (fn [state] ...) returning truthy if goal is reached
   - neighbors-fn: function (fn [state] ...) returning a seq of next states"
  [start goal? neighbors-fn]
  (letfn [(search [curr visited path]
            (cond
              (goal? curr) (conj path curr)
              (visited curr) nil
              :else
              (let [visited' (conj visited curr)
                    path'    (conj path curr)]
                (some #(search % visited' path')
                      (neighbors-fn curr)))))]
    (search start #{} [])))

(def directions
  {[-1 0] "U"
   [1 0] "D"
   [0 -1] "L"
   [0  1] "R"})

(def delta->dir (into {} directions))

(defn valid-neighbors [grid [r c]]
  (for [[[dr dc] _] directions
        :let [nr (+ r dr)
              nc (+ c dc)
              cell (get-in grid [nr nc])]
        :when (#{\. \S} cell)]
    [nr nc]))

(defn path->directions [path]
  (->> (partition 2 1 path)
       (map (fn [[[r1 c1] [r2 c2]]]
              (delta->dir [(- r2 r1) (- c2 c1)])))
       (apply str)))

(defn find-shelter-for-robot [grid [x y]]
  ;; Convert [x y] input to [row col] for get-in
  (let [start [y x]
        goal? #(= \S (get-in grid %))
        path  (dfs start goal? #(valid-neighbors grid %))]
    (if path
      (path->directions path) nil)))

(defn find-instructions-for-shelters [input-grid]
  (let
   [grid (create-matrix input-grid)
    robots (matrix->find-all grid \@)]
    (->> robots
         (map #(find-shelter-for-robot grid %))
         (map count)
         (apply +))))

(defn instructions-for-all-shelters [input-grids]
  (->> input-grids
       (map find-instructions-for-shelters)
       (apply *)))

(defn split-maps [lines]
  (->> lines
       (partition-by str/blank?)
       (remove #(every? str/blank? %))
       (mapv create-matrix)))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day10/input.txt"))))

(deftest test-resolve-circuits-for-example
  (testing "resolving circuits for the example"
    (is (= 28 (instructions-for-all-shelters (split-maps example-grid))))))

(deftest test-resolve-circuits-for-input-file
  (testing "resolving circuits for the example"
    (is (= 26040268800 (instructions-for-all-shelters (split-maps input-file-instructions))))))
