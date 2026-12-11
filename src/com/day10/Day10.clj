(ns com.day10.Day10
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day10/input.txt"))))