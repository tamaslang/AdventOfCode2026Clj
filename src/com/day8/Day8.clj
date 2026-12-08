(ns com.day8.Day8
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def example-input
  ["Seed: abcde"
   "Password start: 60"
   "Password length: 8"])

(defn parse-input [input-lines]
  (let [[_ seed] (re-matches #"^Seed: (\S+)$" (nth input-lines 0))
        [_ start] (re-matches #"^Password start: (\d+)$" (nth input-lines 1))
        [_ length] (re-matches #"^Password length: (\d+)$" (nth input-lines 2))]

    {:seed   seed
     :start  (Integer/parseInt start)
     :length (Integer/parseInt length)}))

(defn solve-for [input-lines]
  (let
   [instructions (parse-input input-lines)
    required-length (+ (:start instructions) (:length instructions))]

    (loop [password (:seed instructions)
           iteration 0]
      (let [start-index iteration
            end-index (inc (* iteration 2))
            new-letters (str/reverse (subs password start-index end-index))]
        (if (>= (count password) required-length) (subs password (dec (:start instructions)) (+ (:start instructions) (:length instructions) -1))
            (recur (str password new-letters)
                   (inc iteration)))))))

(deftest test-solve-for-example-input
  (testing "getting password for example input"
    (is (= "dceacbed" (solve-for example-input)))))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day8/input.txt"))))

(deftest test-solve-for-input-file
  (testing "getting password for input file"
    (is (= "hnnrsmtrnbhrpsmh" (solve-for input-file-instructions)))))

