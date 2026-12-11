(ns com.day11.Day11
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def example-instructions
  ["acc = acc + 48 if acc < 460"
   "acc = 1538 - acc"
   "acc = 2109 - acc if acc > 1055"
   "acc = acc + 513"
   "acc = acc + -8 if acc > 1554"
   "acc = 3937 - acc"
   "acc = 4773 - acc if acc > 2385"
   "acc = acc + 1 if acc > 2380"
   "acc = 4765 - acc if acc < 2382"
   "acc = acc + -1 if acc < 2384"
   "acc = 4769 - acc if acc < 2385"
   "acc = acc + -359"])

(def ops {"+" +
          "-" -
          "<" <
          ">" >})

(defn parse-instruction [instruction]
  (let
   [[_ _ comp1 op comp2 _ _ cond-op comp3] (re-matches #"^(\S+) = (\S+) ([+-]) (\S+)( if (\S+) ([<>]) (\S+))?$" instruction)
    condition (if (some? cond-op) (fn [acc]
                                    ((ops cond-op) acc (parse-long comp3))) (fn [acc] true))
    operation (fn [acc]
                (cond
                  (= "acc" comp1)
                  ((ops op) acc (parse-long comp2))
                  (= "acc" comp2)
                  ((ops op) (parse-long comp1) acc)))]

    (fn [acc] (if (condition acc) (operation acc) acc))))

(defn parse-instructions [instructions]
  (let
   [parsed-instructions (map parse-instruction instructions)]
    (reduce (fn [acc instruction]
              (instruction acc))
            2026
            parsed-instructions)))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day11/input.txt"))))

(deftest test-sample-instructions-for-example
  (testing "parse instructions for example"
    (is (= 3545 (parse-instructions example-instructions)))))

(deftest test-sample-instructions-for-input-file
  (testing "parse instructions for input file"
    (is (= 9104620 (parse-instructions input-file-instructions)))))