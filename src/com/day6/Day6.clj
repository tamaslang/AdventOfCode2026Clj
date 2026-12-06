(ns com.day6.Day6
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def grid-instructions ["7-8"
                        "6-9,8"
                        "1-4,6"
                        "5-7,6,2"
                        "9-2,4"
                        "3-1"
                        "8-3"])

(defn parse-single-instruction [grid-instruction]
  (let
   [[light-id connections-str] (str/split grid-instruction #"-")
    connections (str/split connections-str #",")]
    (apply merge-with into
           (for [conn connections]
             {light-id #{conn}
              conn     #{light-id}}))))

(defn parse-instructions [grid-instructions]
  (->>
   grid-instructions
   (map parse-single-instruction)
   (apply merge-with into)))

;4--9--2
;|  |  |
;1--6--5
;|  |  |
;3--8--7
(defn corner? [instruction]
  (= 2 (count instruction)))

(defn next-neighbor [instructions visited curr y]
  (let [unvisited (cond->> (remove visited (instructions curr))
                    (zero? y) (filter #(<= (count (instructions %)) 3)))]
    (when (seq unvisited)
      (apply max-key
             #(count (filter visited (instructions %)))
             unvisited))))

(defn build-grid [instructions]
  (let [start-node (key (first (filter #(corner? (val %)) instructions)))]
    (loop [curr    start-node
           x       0
           y       0
           dir     1
           max-x   nil
           visited #{start-node}
           grid    {[0 0] start-node}]
      (let [unvisited (remove visited (instructions curr))]
        (cond
          ;; All nodes visited
          (empty? unvisited)
          grid

          ;; End of Row 0: hit the top-right corner (not [0 0], and degree 2)
          ;; Lock in `max-x = x`, drop down to y=1, and flip direction
          (and (zero? y)
               (pos? x)
               (corner? (instructions curr)))
          (let [below (first unvisited)]
            (recur below
                   x
                   (inc y)
                   (- dir)
                   x
                   (conj visited below)
                   (assoc grid [x (inc y)] below)))

          ;; End of any subsequent row: reached the left wall (x = 0) or right wall (x = max-x)
          ;; AND we just arrived at this x (so we haven't stepped horizontally on this row yet)
          (and (pos? y)
               (or (and (= dir 1)  (= x max-x))
                   (and (= dir -1) (zero? x))))
          (let [below (first unvisited)]
            (recur below
                   x
                   (inc y)
                   (- dir)
                   max-x
                   (conj visited below)
                   (assoc grid [x (inc y)] below)))

          ;; Otherwise continue horizontally along the current row
          :else
          (let [nxt    (next-neighbor instructions visited curr y)
                next-x (+ x dir)]
            (recur nxt
                   next-x
                   y
                   dir
                   max-x
                   (conj visited nxt)
                   (assoc grid [next-x y] nxt))))))))

(defn middle-of-the-grid [lines]
  (let [graph (parse-instructions lines)
        grid  (build-grid graph)
        max-x (apply max (map first (keys grid)))
        max-y (apply max (map second (keys grid)))]
    (grid [(quot max-x 2) (quot max-y 2)])))

; TASK 2
(defn flip-vertical
  "Mirrors horizontally across the vertical axis: new-x = max-idx - x, new-y = y"
  [max-idx [x y]]
  [(- max-idx x) y])

(defn flip-horizontal
  "Mirrors vertically across the horizontal axis: new-x = x, new-y = max-idx - y"
  [max-idx [x y]]
  [x (- max-idx y)])

(defn rotate-right
  "Rotates 90 degrees clockwise: new-x = max-idx - y, new-y = x"
  [max-idx [x y]]
  [(- max-idx y) x])

(defn all-transformations
  "Returns all combinations of flips (none, vertical, horizontal) and 0..3 right rotations."
  [max-idx]
  (let [fv  (partial flip-vertical max-idx)
        fh  (partial flip-horizontal max-idx)
        rot (partial rotate-right max-idx)]
    (for [base-fn [identity fv fh]
          rot-cnt (range 4)]
      (apply comp (concat (repeat rot-cnt rot) [base-fn])))))

(defn invert-grid
  "Swaps {[x y] light-id} to {light-id [x y]} for fast O(1) lookup by ID."
  [grid]
  (into {} (for [[coord id] grid] [id coord])))

(defn coord-diff [[x1 y1] [x2 y2]]
  [(- x1 x2) (- y1 y2)])

(defn coord-add [[x1 y1] [x2 y2]]
  [(+ x1 x2) (+ y1 y2)])

(defn find-target-coord
  "Finds the transformation and translation offset that places anchors at their target coords,
   then returns the final [x y] coordinates of `target-id`."
  [grid anchors target-id]
  (let [id->coord (invert-grid grid)
        max-idx   (apply max (map first (keys grid)))
        [[id1 target1] [id2 target2] [id3 target3]] anchors
        p1 (id->coord id1)
        p2 (id->coord id2)
        p3 (id->coord id3)]
    (some (fn [tf]
            (let [offset1 (coord-diff target1 (tf p1))
                  offset2 (coord-diff target2 (tf p2))
                  offset3 (coord-diff target3 (tf p3))]
              (when (= offset1 offset2 offset3)
                (coord-add (tf (id->coord target-id)) offset1))))
          (all-transformations max-idx))))

(deftest test-find-middle-of-the-grid
  (testing "find-middle-of-the-grid"
    (is (= "6" (middle-of-the-grid grid-instructions)))))

(def input-file-instructions (str/split-lines (slurp  (io/resource "com/day6/input.txt"))))

(deftest test-find-middle-of-the-grid-for-input-file
  (testing "find-middle-of-the-grid-for-input-file"
    (is (= "513" (middle-of-the-grid input-file-instructions)))))

;; 1. Sample test from the prompt:
;;    Light "1" -> [11 20], "2" -> [10 22], "3" -> [12 20], find "7" -> [12 22]
(deftest test-part2-on-example
  (testing "sample orientation and translation"
    (let [grid    (build-grid (parse-instructions grid-instructions))
          anchors [["1" [11 20]]
                   ["2" [10 22]]
                   ["3" [12 20]]]]
      (is (= [12 22] (find-target-coord grid anchors "7"))))))

(deftest test-part2-on-input-file
  (testing "full input orientation and translation"
    (let [grid    (build-grid (parse-instructions input-file-instructions))
          anchors [["1" [47 30]]
                   ["2" [29 59]]
                   ["3" [56 35]]]
          result  (find-target-coord grid anchors "2026")]
      (println "Part 2 coordinates for 2026:" result)
      (is (= [45 36] result)))))