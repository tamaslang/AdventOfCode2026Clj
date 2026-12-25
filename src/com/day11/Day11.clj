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

(def instruction-pattern
  #"^(\S+) = (\S+) ([+-]) (\S+)( if (\S+) ([<>]) (\S+))?$")

(defn parse-instruction [instruction]
  (let
   [[_ _ comp1 op comp2 _ _ cond-op comp3] (re-matches instruction-pattern instruction)
    condition (if (some? cond-op) (fn [acc] ((ops cond-op) acc (parse-long comp3))) (fn [_] true))
    operation (fn [acc]
                (cond
                  (= "acc" comp1)
                  ((ops op) acc (parse-long comp2))
                  (= "acc" comp2)
                  ((ops op) (parse-long comp1) acc)))]

    (fn [acc] (if (condition acc) (operation acc) acc))))

(defn parse-instructions [instructions initial-nr]
  (let
   [parsed-instructions (map parse-instruction instructions)]
    (reduce (fn [acc instruction]
              (instruction acc))
            initial-nr
            parsed-instructions)))

;; Part two: run the program backwards, keeping the inclusive ranges [lo hi] of
;; acc values which still end up at the wanted item number.
(defn parse-rule [instruction]
  (let [[_ _ comp1 _ comp2 _ _ cond-op bound] (re-matches instruction-pattern instruction)
        add? (= "acc" comp1)]
    {:add?    add?
     :x       (parse-long (if add? comp2 comp1))
     :cond-op cond-op
     :bound   (some-> bound parse-long)}))

(defn condition-ranges
  "Returns the range of values for which the instruction runs and the range for which it is skipped."
  [{:keys [cond-op bound]}]
  (case cond-op
    "<" [[Long/MIN_VALUE (dec bound)] [bound Long/MAX_VALUE]]
    ">" [[(inc bound) Long/MAX_VALUE] [Long/MIN_VALUE bound]]
    [[Long/MIN_VALUE Long/MAX_VALUE] nil]))

(defn intersect [[a b] [c d]]
  (let [lo (max a c)
        hi (min b d)]
    (when (<= lo hi) [lo hi])))

(defn merge-ranges
  "Sorts the ranges and joins the ones which overlap or touch."
  [ranges]
  (reduce (fn [merged [lo hi :as current]]
            (let [[last-lo last-hi] (peek merged)]
              (if (and last-hi (<= lo (inc last-hi)))
                (conj (pop merged) [last-lo (max last-hi hi)])
                (conj merged current))))
          []
          (sort ranges)))

(defn undo-instruction [ranges {:keys [add? x] :as rule}]
  (let [[runs skipped] (condition-ranges rule)
        undo (fn [[lo hi]]
               (if add?
                 [(- lo x) (- hi x)]
                 [(- x hi) (- x lo)]))]
    (merge-ranges
     (concat (keep #(intersect (undo %) runs) ranges)
             (when skipped
               (keep #(intersect % skipped) ranges))))))

(defn find-location-ranges [instructions item-nr]
  (reduce undo-instruction
          [[item-nr item-nr]]
          (reverse (map parse-rule instructions))))

(defn find-location-ids
  "Every location id which produces the item number, in ascending order."
  [instructions item-nr]
  (mapcat (fn [[lo hi]] (range lo (inc hi)))
          (find-location-ranges instructions item-nr)))

(defn count-location-ids [instructions item-nr]
  (reduce (fn [total [lo hi]] (+ total (inc (- hi lo))))
          0
          (find-location-ranges instructions item-nr)))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day11/input.txt"))))

(deftest test-sample-instructions-for-example
  (testing "parse instructions for example"
    (is (= 3545 (parse-instructions example-instructions 2026)))))

(deftest test-sample-instructions-for-input-file
  (testing "parse instructions for input file"
    (is (= 9104620 (parse-instructions input-file-instructions 2026)))))

(def example-location-ids
  [412 415 416 421 422 423 424 429 430 433 438 441 442 447
   448 449 450 455 456 459 460 463 464 469 470 471 472 477
   478 481 486 489 490 495 496 497 498 503 504 507])

(deftest test-find-location-ids-for-example
  (testing "finding every location id for the example"
    (is (= example-location-ids
           (find-location-ids example-instructions 2026)))
    (is (= 40 (count-location-ids example-instructions 2026)))))

(deftest test-find-location-ids-for-input-file
  (testing "finding every location id for the example"
    (is (= 165945186121400 (count-location-ids input-file-instructions 2026)))))
