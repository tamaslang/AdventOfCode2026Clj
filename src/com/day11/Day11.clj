(ns com.day11.Day11
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def example-instructions
  "acc = acc + 48 if acc < 460"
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
  "acc = acc + -359"
  )

(def parse-instruction [instruction]
  (cond
    ;; Pattern 1: "A is at 10606,13707"
    (re-find #"acc = is at " instruction-line)
    (let [[_ id x y] (re-matches #"^(\S+) is at (-?\d+),(-?\d+)$" instruction-line)]
      {:id           id
       :type         :absolute
       :coords       [(parse-long x) (parse-long y)]
       :dependencies #{}})
)

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day11/input.txt"))))