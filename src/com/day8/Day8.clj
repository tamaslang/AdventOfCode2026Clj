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

(defn block-start [seed-len i]
  (+ seed-len (quot (* i (inc i)) 2)))

(defn find-block [seed-len p]
  (loop [i (long (Math/sqrt (* 2.0 (- p seed-len))))]   ; estimate
    (cond
      (> (block-start seed-len i) p) (recur (dec i))
      (<= (block-start seed-len (inc i)) p) (recur (inc i))
      :else i)))


(defn char-at [seed p]
  (let [seed-len (count seed)]
    (if (< p seed-len)
      (nth seed p)
      (let [i (find-block seed-len p)
            j (- p (block-start seed-len i))]
        (recur seed (- (* 2 i) j))))))

(def part-two-offset 100000000000000)

(defn solve-for-with-backtrack
  ([input-lines] (solve-for-with-backtrack input-lines part-two-offset))
  ([input-lines offset]
   (let [{:keys [seed start length]} (parse-input input-lines)
         first-position (+ offset (dec start))]
     (apply str (map #(char-at seed (+ first-position %)) (range length))))))

(deftest test-solve-for-example-input
  (testing "getting password for example input"
    (is (= "dceacbed" (solve-for example-input)))))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day8/input.txt"))))

(deftest test-solve-for-input-file
  (testing "getting password for input file"
    (is (= "hnnrsmtrnbhrpsmh" (solve-for input-file-instructions)))))

(deftest test-solve-for-input-file-with-backtrack
  (testing "backtracking without offset matches the generated string"
    (is (= "hnnrsmtrnbhrpsmh" (solve-for-with-backtrack input-file-instructions 0)))))

(deftest test-solve-for-example-input-with-backtrack
  (testing "getting part two password for example input"
    (is (= "edebcaac" (solve-for-with-backtrack example-input)))))

(deftest test-solve-for-input-file-with-backtrack
  (testing "getting part two password for example input"
    (is (= "shmtrnbpprhmtbps" (solve-for-with-backtrack input-file-instructions)))))
