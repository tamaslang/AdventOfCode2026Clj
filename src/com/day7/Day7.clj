(ns com.day7.Day7
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def location-instructions ["A is at 10606,13707"
                            "B is +17,-161 from A"
                            "C is -91,+60 from D"
                            "E is at 10379,13888"
                            "G is +0,-0 from H"
                            "SHOVEL is between F and C"
                            "F is at 9960,13817"
                            "D is between E and B"])

(defn parse-instruction [instruction-line]
  (cond
    ;; Pattern 1: "A is at 10606,13707"
    (re-find #" is at " instruction-line)
    (let [[_ id x y] (re-matches #"^(\S+) is at (-?\d+),(-?\d+)$" instruction-line)]
      {:id           id
       :type         :absolute
       :coords       [(parse-long x) (parse-long y)]
       :dependencies #{}})

    ;; Pattern 2: "B is +17,-161 from A"
    (re-find #" from " instruction-line)
    (let [[_ id dx dy ref-id] (re-matches #"^(\S+) is ([+-]?\d+),([+-]?\d+) from (\S+)$" instruction-line)]
      {:id           id
       :type         :offset
       :offset       [(parse-long dx) (parse-long dy)]
       :dependencies #{ref-id}})

    ;; Pattern 3: "SHOVEL is between F and C"
    (re-find #" is between " instruction-line)
    (let [[_ id a b] (re-matches #"^(\S+) is between (\S+) and (\S+)$" instruction-line)]
      {:id           id
       :type         :between
       :pair         [a b]
       :dependencies #{a b}})))

(defn parse-all-instructions [lines]
  (->> lines
       (remove str/blank?)
       (map parse-instruction)
       (into {} (map (juxt :id identity)))))

(def resolve-node
  (memoize
    (fn [instructions id]
      (let [node (get instructions id)]
        (when-not node
          (throw (ex-info (str "Node not found: " (pr-str id))
                          {:missing-id id
                           :known-ids  (keys instructions)})))
        (let [{:keys [type coords offset pair dependencies]} node]
          (case type
            :absolute coords

            :offset
            (let [[rx ry] (resolve-node instructions (first dependencies))
                  [dx dy] offset]
              [(+ rx dx) (+ ry dy)])

            :between
            (let [[a b]   pair
                  [x1 y1] (resolve-node instructions a)
                  [x2 y2] (resolve-node instructions b)]
              [(quot (+ x1 x2) 2) (quot (+ y1 y2) 2)])

            (throw (ex-info (str "Unknown node type " (pr-str type)
                                 " for node " (pr-str id))
                            {:id id :node node}))))))))

(defn resolve [lines node-id]
  (let [instructions (parse-all-instructions lines)]
    (resolve-node instructions node-id)))

(deftest test-parse-instructions
  (testing "dx dy for SHOVEL"
    (is (= [10185 13797] (resolve location-instructions "SHOVEL"))))
  )

(def input-file-instructions (str/split-lines (slurp (io/resource "com/day7/input.txt"))))

(deftest test-parse-instructions-for-input-file
  (testing "dx dy for SHOVEL in input file"
    (is (= [11800 11207] (resolve input-file-instructions "SHOVEL"))))
  )

(deftest test-parse-instructions-for-input-file-task2
  (testing "dx dy for X in input file"
    (is (= [11800 11207] (resolve input-file-instructions "N"))))
  )
