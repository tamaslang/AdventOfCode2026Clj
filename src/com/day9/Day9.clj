(ns com.day9.Day9
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.set :as set]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def example-mainboard ["...#.."
                        "......"
                        "F...F."
                        "L..7.."
                        "......"
                        "...#.."])

(def input-file-mainboard
  (str/split-lines (slurp (io/resource "com/day9/input.txt"))))

(def connection-map
  {[false false true  true]  \|   ;; top + bottom
   [true  true  false false] \-   ;; left + right
   [false true  false true]  \F   ;; right + bottom
   [false true  true  false] \L   ;; right + top
   [true  false false true]  \7   ;; left + bottom
   [true  false true  false] \J}) ;; left + top

(defn get-tile [board already-resolved pos]
  (or (already-resolved pos)
      (matrix->get-xy board pos)))

(defn can-resolve? [board already-resolved [x y]]
  (let [left   (get-tile board already-resolved [(dec x) y])
        right  (get-tile board already-resolved [(inc x) y])
        top    (get-tile board already-resolved [x (dec y)])
        bottom (get-tile board already-resolved [x (inc y)])

        ;; 1. Neighbors that ALREADY connect to [x y] (true = forced connection)
        must-connect
        [(contains? #{\- \F \L} left)
         (contains? #{\- \J \7} right)
         (contains? #{\| \7 \F} top)
         (contains? #{\| \J \L} bottom)]

        ;; 2. Neighbors that COULD still connect to [x y] (false = blocked / out-of-bounds / wrong pipe)
        can-connect
        [(contains? #{\- \F \L \.} left)
         (contains? #{\- \J \7 \.} right)
         (contains? #{\| \7 \F \.} top)
         (contains? #{\| \J \L \.} bottom)]]

    ;; Resolves if EITHER 2 neighbors already force a connection,
    ;; OR 2 directions are blocked leaving only 2 possible connections:
    (or (connection-map must-connect)
        (connection-map can-connect))))

(defn resolve-undefined [input-lines]
  (let [board      (create-matrix input-lines)
        unresolved (set (matrix->find-all board \.))
        resolved   (into {}
                         (map (fn [[v c]] [c v]))
                         (matrix->find-all-with-fmatching board #(not= % \.)))]
    (loop [resolved-pos   resolved
           unresolved-pos unresolved]
      (let [newly-resolved (into {}
                                 (keep (fn [pos]
                                         (when-let [res (can-resolve? board resolved-pos pos)]
                                           [pos res])))
                                 unresolved-pos)]
        (if (empty? newly-resolved)
          resolved-pos
          (recur (merge resolved-pos newly-resolved)
                 (set/difference unresolved-pos (set (keys newly-resolved)))))))))

(def base-print-time
  {\| 2
   \- 3
   \F 5
   \7 7
   \L 11
   \J 13
   \# 0})

(defn position-factor [[x y]]
  (+ 1 y (* 1000 x)))

(defn tile-score [[pos ch]]
  (* (get base-print-time ch 0)
     (position-factor pos)))

(defn total-print-time [resolved-pos]
  (reduce-kv (fn [acc pos ch]
               (+ acc (tile-score [pos ch])))
             0
             resolved-pos))

(deftest test-resolve-circuits
  (testing "resolving circuits for the example"
    (is (= 290521 (total-print-time (resolve-undefined example-mainboard))))))

(deftest test-resolve-circuits
  (testing "resolving circuits for the example"
    (is (= 290521 (total-print-time (resolve-undefined input-file-mainboard))))))




