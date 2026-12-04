(ns com.day4.Day4
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(defn match-or-nil [c1 c2]
  (cond
    (= c1 \?) c2 ; return c2 as it might be not question mark (stronger order)
    (= c2 \?) c1 ; return c1 as it might be not question mark (stronger order)
    (not= c1 c2) nil
    :else c1))

(defn match-pairs [s1 s2]
  (reduce (fn [acc [c1 c2]]
            (if-let [c (match-or-nil c1 c2)]
              (conj acc c)
              (reduced nil)))
          []
          (map vector s1 s2)))

(defn match-barcode-at-length [barcode instruction-length]
  (reduce (fn [current-instruction next-instruction]
            (if-let [result (match-pairs current-instruction next-instruction)]
              result
              (reduced false)))
          (partition instruction-length instruction-length (repeat \?) barcode)))

(defn match-barcode [barcode]
  (first (filter #(match-barcode-at-length barcode %)
                 (range 1 (inc (count barcode))))))

(defn match-all-barcodes [barcodes]
  (->>
   barcodes
   (map match-barcode)
   (apply +)))

(deftest test-shortest-instruction-for-single-barcode
  (testing "testing find shortest-instruction"
    (is (= 3 (match-barcode "rgbrgbrgbr")))))

(def example-barcodes ["rgbrgbrgbr"
                       "?rv"
                       "o??v???y"
                       "??bg?v??"
                       "??b?????"
                       "???"])

(deftest test-shortest-instruction-for-all-barcodes
  (testing "testing find shortest-instruction"
    (is (= 16 (match-all-barcodes example-barcodes)))))

(def input-file-barcodes (str/split-lines (slurp  (io/resource "com/day4/input.txt"))))

(deftest test-shortest-instruction-for-all-barcodes-in-input-file
  (testing "testing find shortest-instruction"
    (is (= 8052 (match-all-barcodes input-file-barcodes)))))

;;;;;;;;;;;;
;
; TASK 2 
;
;;;;;;;;;;;;
(def example-barcodes-for-single-barcode ["rro??"
                                          "?g"
                                          "?g???"
                                          "??r?????"
                                          "??g?"
                                          "??"
                                          "yy?v?o"
                                          "???v"
                                          "b?g??"
                                          "?y??v?or"
                                          "????r?o"
                                          "??"
                                          "?????"
                                          "?r??v?r"])

(deftest test-shortest-instruction-for-all-barcodes-when-single
  (testing "testing find shortest-instruction"
    (is (= 16 (match-barcode (str/join example-barcodes-for-single-barcode))))))

(deftest test-shortest-instruction-for-all-barcodes-when-single
  (testing "testing find shortest-instruction"
    (is (= 1984 (match-barcode (str/join input-file-barcodes))))))
