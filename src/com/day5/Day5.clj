(ns com.day5.Day5
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def input-file-buttons (str/split (slurp (io/resource "com/day5/input.txt")) #"\s"))

(defn append-num [a b]
  (parse-long (str a b)))

(defn replace-digit [n target replacement]
  (-> (str n)
      (str/replace (str target) (str replacement))
      parse-long))

(def example-buttons ["[9]"
                      "[*9]"
                      "[/2]"
                      "[1->9]"
                      "[oct]"
                      "[bksp]"])

(defn apply-operand [nr op]
  (condp re-find op
    #"^\[(\d+)\]$" :>> (fn [[_ n]] (append-num nr n))                      ; [9]
    #"^\[\*(\d+)\]$" :>> (fn [[_ n]] (* nr (parse-long n)))                ; [*9]
    #"^\[/(\d+)\]$"  :>> (fn [[_ n]] (long (/ nr (parse-long n))))          ; [/2]
    #"^\[(\d+)->(\d+)\]$"  :>> (fn [[_ n1 n2]] (replace-digit nr n1 n2))   ; [1->9]
    #"^\[oct]$"  :>> (fn [[_]] (parse-long (format "%o" nr)))              ; [oct]
    #"^\[bksp]$"  :>> (fn [[_]] (long (/ nr 10)))                           ; [bksp]
    nr))

(defn find-all-combinations [screens buttons presses max-number-on-screen]
  (if (zero? presses)
    screens
    (recur (->> screens
                (mapcat (fn [screen]
                          (map (fn [btn] (apply-operand screen btn))
                               buttons)))
                (filter #(<= % max-number-on-screen))
                distinct)
           buttons
           (dec presses)
           max-number-on-screen)))

(defn find-sum-of-all-unique-combinations
  [buttons presses max-number]
  (->>
   (find-all-combinations [0] buttons presses max-number)
   (apply +)))

(deftest test-all-combinations-for-example
  (testing "find-all-combinations-for-the-example"
    (is (= 4268 (find-sum-of-all-unique-combinations example-buttons 3 999)))))

(deftest test-all-combinations-for-input-file
  (testing "find-all-combinations-for-the-input-file"
    (is (= 24342 (find-sum-of-all-unique-combinations input-file-buttons 3 999)))))


(deftest test-all-combinations-for-example-any-presses
  (testing "find-all-combinations-for-the-example-when-any-presses"
    (is (= 35332647 (find-sum-of-all-unique-combinations example-buttons 20 9999)))))

(deftest test-all-combinations-for-input-file-any-presses
  (testing "find-all-combinations-for-the-input-file-when-any-presses"
    (is (= 38080805 (find-sum-of-all-unique-combinations input-file-buttons 20 9999)))))