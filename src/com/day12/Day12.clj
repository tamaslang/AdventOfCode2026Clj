(ns com.day12.Day12
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day12/input.txt"))))