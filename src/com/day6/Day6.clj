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

(deftest test-find-middle-of-the-grid
  (testing "find-middle-of-the-grid"
    (is (= "6" (middle-of-the-grid grid-instructions)))))

(def input-file-instructions (str/split-lines (slurp  (io/resource "com/day6/input.txt"))))

(deftest test-find-middle-of-the-grid-for-input-file
  (testing "find-middle-of-the-grid-for-input-file"
    (is (= "513" (middle-of-the-grid input-file-instructions)))))

