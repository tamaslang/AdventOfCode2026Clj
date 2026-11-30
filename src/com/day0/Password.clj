(ns com.day0.Password
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(defn parse-instruction
  [instruction]
  (let [direction (first instruction)
        number (apply str (rest instruction))]
    (*
     (Integer/parseInt number)
     (if (= direction \L) -1 1))))

(defn find-password
  "Should find password based on rotation to 0"
  [instructions]
  (last (reduce (fn [[current-pos count] instruction]
                  (let [new-pos (+ current-pos (parse-instruction instruction))]
                    [new-pos
                     (if (zero? (mod new-pos 100)) (inc count) count)]))

                [50 0]
                instructions)))

(defn dial-zero? [number]
  (zero? (mod number 100)))

(defn calculate-turn
  [old-pos
   new-pos]
  (let
   [step (if (< old-pos new-pos) 1 -1)
    stops (vec (range old-pos (+ new-pos step) step))
    removed-lead-zero (if (dial-zero? (first stops)) (rest stops) stops)]
    (->>
     removed-lead-zero
     (filter dial-zero?)
     count)))

(defn find-password-2
  "Should find password based on rotation to 0"
  [instructions]
  (last (reduce (fn [[current-pos count] instruction]
                  (let [parsed-instruction (parse-instruction instruction)
                        new-pos (+ current-pos parsed-instruction)]
                    [new-pos (+ count (calculate-turn current-pos new-pos))]))

                [50 0]
                instructions)))

;;;;;;;;;;;;;;;;;;;
;      TESTS      ;
;;;;;;;;;;;;;;;;;;;

(deftest task-1-should-find-password-for-locations-for-the-example
  (testing "Should find password using dial for the example"
    (is (= 3 (find-password ["L68"
                             "L30"
                             "R48"
                             "L5"
                             "R60"
                             "L55"
                             "L1"
                             "L99"
                             "R14"
                             "L82"])))))

(def input-file (str/split-lines (slurp  (io/resource "com/day0/input.txt"))))

(deftest task-1-should-find-password-for-locations-for-the-input-file
  (testing "Should find password for the input file"
    (is (= 1100 (find-password input-file)))))

(deftest test-calculate-turn
  ; no turn
  (testing "single direction movement 20 R60, no turn"
    (is (= 0 (calculate-turn 20 80))))

  (testing "single direction movement 60 L40, no turn"
    (is (= 0 (calculate-turn 60 20))))

  ; 1 turn
  (testing "single direction movement 20 R90, 1 turn"
    (is (= 1 (calculate-turn 20 110))))

  (testing "single direction movement 20 L90, 1 turn"
    (is (= 1 (calculate-turn 20 -70))))

  ; more turns
  (testing "single direction movement 20 R190, 2 turn"
    (is (= 2 (calculate-turn 20 210))))

  (testing "single direction movement 20 L190, 2 turn"
    (is (= 2 (calculate-turn 20 -170))))

  ; start from 0, 0 turn
  (testing "single direction movement 0 R70, 0 turn"
    (is (= 0 (calculate-turn 0 70))))

  (testing "single direction movement 0 L30, 0 turn"
    (is (= 0 (calculate-turn 0 -30))))

  ; start from 0, more turns
  (testing "single direction movement 0 R170, 1 turn"
    (is (= 1 (calculate-turn 0 170))))

  (testing "single direction movement 0 L130, 1 turn"
    (is (= 1 (calculate-turn 0 -130))))

  ; ends at 0, count 1
  (testing "single direction movement 55 R45, 1 turn"
    (is (= 1 (calculate-turn 55 100))))

  (testing "single direction movement 55 L55, 1 turn"
    (is (= 1 (calculate-turn 55 0)))))

(deftest task-2-should-find-password-for-locations-for-the-example
  (testing "Should find password using dial for the example"
    (is (= 6 (find-password-2 ["L68"
                               "L30"
                               "R48"
                               "L5"
                               "R60"
                               "L55"
                               "L1"
                               "L99"
                               "R14"
                               "L82"]))))

  (deftest task-2-should-find-password-for-locations-for-the-input-file
    (testing "Should find password for the input file"
      (is (= 6358 (find-password-2 input-file))))))