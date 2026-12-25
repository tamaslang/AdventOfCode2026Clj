(ns com.day12.Day12
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day12/input.txt"))))

(defn parse-room
  "Turns the header, recursive grid and mundane grid of a room into [name room]."
  [[[header] grid mundane]]
  (let [[_ room-name] (re-matches #"^Room \"(.)\":$" header)]
    [(first room-name) {:grid    (create-matrix grid)
                        :mundane (create-matrix mundane)}]))

(defn parse-rooms [input-lines]
  (->> input-lines
       (partition-by str/blank?)
       (remove #(str/blank? (first %)))
       (partition 3)
       (map parse-room)
       (into {})))

(def example-input
  (str/split-lines
   "Room \"T\":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room \"t\":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room \"9\":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room \"2\":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##"))

(deftest test-parse-rooms
  (let [rooms (parse-rooms example-input)]
    (testing "every room is parsed"
      (is (= #{\T \t \9 \2} (set (keys rooms)))))
    (testing "recursive grid and mundane shape are stored"
      (is (= (vec "92tt9") (first (get-in rooms [\T :grid]))))
      (is (= (vec "##..#") (second (get-in rooms [\T :mundane])))))
    (testing "recursive grids only use known rooms"
      (is (every? rooms (mapcat #(apply concat (:grid %)) (vals rooms)))))
    (testing "every mundane room has its doors in the middle of each wall"
      (doseq [{:keys [mundane]} (vals rooms)]
        (let [sides [(first mundane) (last mundane) (map first mundane) (map last mundane)]]
          (is (every? #(= (seq "##.##") (seq %)) sides)))))))

;; Step 2: fewest steps between each pair of doors of a mundane room.
(defn doors
  "Position [row col] of the door in the middle of each wall."
  [mundane]
  (let [last-index (dec (count mundane))
        middle     (quot last-index 2)]
    {:left   [middle 0]
     :right  [middle last-index]
     :top    [0 middle]
     :bottom [last-index middle]}))

(def door-pairs
  [[:left :right] [:left :top] [:left :bottom]
   [:right :top] [:right :bottom] [:top :bottom]])

(defn steps-from
  "Breadth-first search, returns the steps from start to every reachable empty cell."
  [mundane start]
  (loop [frontier [start]
         steps    {start 0}
         depth    1]
    (if (empty? frontier)
      steps
      (let [next-frontier (distinct (for [[r c] frontier
                                          [dr dc] [[-1 0] [1 0] [0 -1] [0 1]]
                                          :let [cell [(+ r dr) (+ c dc)]]
                                          :when (and (= \. (get-in mundane cell))
                                                     (not (steps cell)))]
                                      cell))]
        (recur next-frontier
               (into steps (map (fn [cell] [cell depth])) next-frontier)
               (inc depth))))))

(defn door-distances
  "Steps for each door pair, nil when the doors are not connected."
  [mundane]
  (let [positions (doors mundane)]
    (into {}
          (map (fn [[from to :as pair]]
                 [pair (get (steps-from mundane (positions from)) (positions to))]))
          door-pairs)))

(deftest test-door-distances
  (testing "distances between the doors of example room T"
    (is (= {[:left :right]   6
            [:left :top]     8
            [:left :bottom]  4
            [:right :top]    4
            [:right :bottom] 4
            [:top :bottom]   6}
           (door-distances (get-in (parse-rooms example-input) [\T :mundane]))))))

;; Step 3: a recursive room only has one usable door per wall (the middle one), so its
;; 6 distances follow from the distances of the rooms in its grid.
(def offsets {:left [0 -1] :right [0 1] :top [-1 0] :bottom [1 0]})

(def opposite {:left :right :right :left :top :bottom :bottom :top})

(defn neighbour-doors
  "Doors reachable from a door [position side] in one move, as [door steps]."
  [grid child-distances [position side]]
  (let [distances (child-distances (get-in grid position))
        through   (for [to (keys offsets)
                        :let [steps (or (distances [side to]) (distances [to side]))]
                        :when steps]
                    [[position to] steps])
        next-room (mapv + position (offsets side))]
    (cond->> through
      (get-in grid next-room) (cons [[next-room (opposite side)] 1]))))

(defn dijkstra
  "Fewest steps from start to every reachable node."
  [start neighbours-fn]
  (let [queue (java.util.PriorityQueue. ^java.util.Comparator (fn [a b] (compare (first a) (first b))))]
    (.add queue [0 start])
    (loop [best (transient {})]
      (if-let [[steps node] (.poll queue)]
        (if (get best node)
          (recur best)
          (do (doseq [[neighbour cost] (neighbours-fn node)
                      :when (not (get best neighbour))]
                (.add queue [(+ steps cost) neighbour]))
              (recur (assoc! best node steps))))
        (persistent! best)))))

(defn block-distances
  "The 6 door distances of a grid of rooms with known distances."
  [grid child-distances]
  (let [positions (doors grid)
        door      (fn [side] [(positions side) side])
        reached   (into {}
                        (map (fn [from]
                               [from (dijkstra (door from) #(neighbour-doors grid child-distances %))]))
                        (distinct (map first door-pairs)))]
    (into {}
          (map (fn [[from to :as pair]]
                 [pair (get-in reached [from (door to)])]))
          door-pairs)))

(defn next-level [rooms distances]
  (update-vals rooms #(block-distances (:grid %) distances)))

(defn fewest-steps
  "Steps from the left to the right of room T after the given number of recursive expansions."
  [rooms expansions]
  (let [mundane-level (update-vals rooms #(door-distances (:mundane %)))
        levels        (iterate #(next-level rooms %) mundane-level)]
    (get-in (nth levels (inc expansions)) [\T [:left :right]])))

(deftest test-fewest-steps-for-example
  (let [rooms (parse-rooms example-input)]
    (testing "no recursive expansion"
      (is (= 40 (fewest-steps rooms 0))))
    (testing "eight recursive expansions"
      (is (= 19472200 (fewest-steps rooms 8))))))


(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day12/input.txt"))))

(deftest test-fewest-steps-for-input-file
  (let [rooms (parse-rooms input-file-instructions)]
    (testing "no recursive expansion"
      (is (= 1306 (fewest-steps rooms 0))))
    (testing "eight recursive expansions"
      (is (= 990240950358056 (fewest-steps rooms 8))))))

