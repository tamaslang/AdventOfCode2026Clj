(ns com.day9.Day9
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day9/input.txt"))))

(def example-mainboard ["...#.."
                        "......"
                        "F...F."
                        "L..7.."
                        "......"
                        "...#.."])

; IDEA
; resolve n -> resolve all neighbours -> return

; collect all unresolved coords into SET!
;
; UNRESOLVED [...]
; RESOLVED [...]
; if coord[x y] is not in resolved:
;   attempt to resolve coord [x,y]
;   if resolve
;| takes 2 microseconds to print.
;- takes 3 microseconds to print.
;F takes 5 microseconds to print.
;7 takes 7 microseconds to print.
;L takes 11 microseconds to print.
;J takes 13 microseconds to print.
(def connection-map
  {[true true false false] \-
   [false false true true] \|
   [true false true false] \J
   [true false false true] \7
   [false true true false] \L
   [false true false true] \F})

(defn resolves [can-connect-left can-connect-right can-connect-top can-connect-bottom]
  (println "resolve " [can-connect-left can-connect-right can-connect-top can-connect-bottom])
  (connection-map [can-connect-left can-connect-right can-connect-top can-connect-bottom]))

(defn resolve? [board [x y]]
  (let
   [can-connect-left (contains? #{\- \F \L \.} (matrix->get-xy board [(dec x) y]))
    can-connect-right (contains? #{\- \J \7 \.} (matrix->get-xy board [(inc x) y]))
    can-connect-bottom (contains? #{\| \J \L \.} (matrix->get-xy board [x (inc y)]))
    can-connect-top (contains? #{\| \7 \F \.} (matrix->get-xy board [x (dec y)]))]
    (println "can-connect-left" can-connect-left)
    (println "can-connect-right" can-connect-right)
    (println "can-connect-bottom" can-connect-bottom)
    (println "can-connect-top" can-connect-top)
    (resolves can-connect-left can-connect-right can-connect-top can-connect-bottom)))

(defn resolve-undefined [input-lines]
  (let
   [board (create-matrix input-lines)
    unresolved (matrix->find-all board \.)
    resolved (matrix->find-all-pos-with-fmatching board (fn [char] (not= char \.)))]
    (print-matrix board)
    (println "unresolved " unresolved)
    (println "resolved " resolved)
    (println "char-at " (matrix->get-xy board [3 0]))

    (loop [visited #{}
           unresolved unresolved
           resolved resolved]
      (println "unresolved " unresolved)
      (if (not-empty unresolved)
        (recur visited unresolved resolved)
        resolved))))

;| takes 2 microseconds to print.
;- takes 3 microseconds to print.
;F takes 5 microseconds to print.
;7 takes 7 microseconds to print.
;L takes 11 microseconds to print.
;J takes 13 microseconds to print.
(deftest test-resolve-circuits
  (testing "resolving circuits for the example"
    (is (= 10 (resolve-undefined example-mainboard)))))





