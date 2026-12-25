(ns com.day10.Day10
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def example-grid
  ["###################"
   "#@#...#@....#@....#"
   "#.#.#.#.###.#.#####"
   "#...#.#.#.#.#.#...#"
   "#.#####.#.#.#.#.#.#"
   "#....S#...#S#...#S#"
   "###################"])

(defn dfs
  "Generic depth-first search.
   - start: initial state
   - goal?: predicate (fn [state] ...) returning truthy if goal is reached
   - neighbors-fn: function (fn [state] ...) returning a seq of next states"
  [start goal? neighbors-fn]
  (letfn [(search [curr visited path]
            (cond
              (goal? curr) (conj path curr)
              (visited curr) nil
              :else
              (let [visited' (conj visited curr)
                    path'    (conj path curr)]
                (some #(search % visited' path')
                      (neighbors-fn curr)))))]
    (search start #{} [])))

(def directions
  {[-1 0] "U"
   [1 0] "D"
   [0 -1] "L"
   [0  1] "R"})

(def delta->dir (into {} directions))

(defn valid-neighbors [grid [r c]]
  (for [[[dr dc] _] directions
        :let [nr (+ r dr)
              nc (+ c dc)
              cell (get-in grid [nr nc])]
        :when (#{\. \S} cell)]
    [nr nc]))

(defn path->directions [path]
  (->> (partition 2 1 path)
       (map (fn [[[r1 c1] [r2 c2]]]
              (delta->dir [(- r2 r1) (- c2 c1)])))
       (apply str)))

(defn find-shelter-for-robot [grid [x y]]
  ;; Convert [x y] input to [row col] for get-in
  (let [start [y x]
        goal? #(= \S (get-in grid %))
        path  (dfs start goal? #(valid-neighbors grid %))]
    (if path
      (path->directions path) nil)))

(defn find-instructions-for-shelters [input-grid]
  (let
   [grid (create-matrix input-grid)
    robots (matrix->find-all grid \@)]
    (->> robots
         (map #(find-shelter-for-robot grid %))
         (map count)
         (apply +))))

(defn instructions-for-all-shelters [input-grids]
  (->> input-grids
       (map find-instructions-for-shelters)
       (apply *)))

(defn split-maps [lines]
  (->> lines
       (partition-by str/blank?)
       (remove #(every? str/blank? %))
       (mapv create-matrix)))

;; Part two: every instruction is broadcast, so the state is the position of all robots.
;; Assumes each robot has its own sealed-off area, so robots never block each other.
(defn move-robot [grid [r c] [dr dc]]
  (let [target [(+ r dr) (+ c dc)]]
    (if (#{\. \S \@} (get-in grid target))
      target
      [r c])))

;; A* search. The heuristic is the exact number of instructions a small group of robots
;; needs on its own, which can never exceed what all robots need together.
(def max-exact-states 2500000)
(def max-group-states 100000)

(defn robot-area
  "Numbers the cells a robot can reach and precomputes where each instruction takes it."
  [grid start]
  (let [neighbours (fn [cell] (map #(move-robot grid cell %) (keys directions)))
        cells      (loop [seen #{start}, stack [start]]
                     (if-let [cell (peek stack)]
                       (let [found (remove seen (distinct (neighbours cell)))]
                         (recur (into seen found) (into (pop stack) found)))
                       (vec seen)))
        ids        (zipmap cells (range))]
    {:size  (count cells)
     :moves (vec (for [delta (keys directions)]
                   (mapv #(ids (move-robot grid % delta)) cells)))
     :start (ids start)
     :goal  (ids (first (filter #(= \S (get-in grid %)) cells)))}))

(defn preimages
  "For every cell, the cells which end up there after the move."
  [row]
  (reduce-kv (fn [acc from to] (update acc to conj from))
             (vec (repeat (count row) []))
             row))

(defn distance-table
  "Searches backwards from the shelters. Returns a fn giving the distance for a state."
  [areas group]
  (let [members (mapv areas group)
        sizes   (mapv :size members)
        strides (vec (butlast (reductions * 1 sizes)))
        total   (reduce * sizes)
        encode  (fn [cells] (reduce + (map * cells strides)))
        back    (mapv (fn [area] (mapv preimages (:moves area))) members)
        dist    (int-array total -1)
        queue   (java.util.ArrayDeque.)
        goal    (encode (map :goal members))]
    (aset dist goal 0)
    (.add queue goal)
    (while (seq queue)
      (let [state (long (.poll queue))
            steps (inc (aget dist state))]
        (doseq [move (range (count directions))
                previous (reduce (fn [acc i]
                                   (let [stride (strides i)
                                         cell   (mod (quot state stride) (sizes i))]
                                     (for [partial-state acc
                                           from (get-in back [i move cell])]
                                       (+ partial-state (* from stride)))))
                                 [0]
                                 (range (count members)))]
          (when (neg? (aget dist previous))
            (aset dist previous steps)
            (.add queue previous)))))
    (fn [state]
      (aget dist (encode (map state group))))))

(defn robot-groups
  "All robots together if that is small enough, otherwise overlapping smaller groups."
  [areas]
  (let [n     (count areas)
        sizes (map :size areas)]
    (if (<= (reduce *' sizes) max-exact-states)
      [(vec (range n))]
      (let [largest    (apply max sizes)
            group-size (count (take-while #(<= % max-group-states)
                                          (rest (iterate #(*' % largest) 1))))]
        (for [i (range n)]
          (mapv #(mod (+ i %) n) (range (max 1 group-size))))))))

(defn a-star
  "Returns the fewest steps from start to goal, or nil if unreachable."
  [start goal neighbors-fn heuristic]
  (loop [queue (sorted-map (heuristic start) [[start 0]])
         best  {start 0}]
    (when-let [[estimate entries] (first queue)]
      (let [[state steps] (peek entries)
            queue         (if (= 1 (count entries))
                            (dissoc queue estimate)
                            (assoc queue estimate (pop entries)))]
        (if (= state goal)
          steps
          (let [steps' (inc steps)
                better (filter #(< steps' (get best % Long/MAX_VALUE))
                               (distinct (neighbors-fn state)))]
            (recur (reduce (fn [q s]
                             (update q (+ steps' (heuristic s)) (fnil conj []) [s steps']))
                           queue
                           better)
                   (reduce #(assoc %1 %2 steps') best better))))))))

(defn find-broadcast-instructions-for-shelters [input-grid]
  (let [grid      (create-matrix input-grid)
        areas     (mapv (fn [[x y]] (robot-area grid [y x])) (matrix->find-all grid \@))
        tables    (mapv #(distance-table areas %) (robot-groups areas))
        broadcast (fn [state]
                    (for [move (range (count directions))]
                      (mapv (fn [area cell] (get-in area [:moves move cell])) areas state)))
        heuristic (fn [state] (reduce max (map #(% state) tables)))]
    (a-star (mapv :start areas) (mapv :goal areas) broadcast heuristic)))

(defn broadcast-instructions-for-all-shelters [input-grids]
  (->> input-grids
       (map find-broadcast-instructions-for-shelters)
       (apply *)))

(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day10/input.txt"))))

(deftest test-resolve-circuits-for-example
  (testing "resolving circuits for the example"
    (is (= 28 (instructions-for-all-shelters (split-maps example-grid))))))

(deftest test-resolve-circuits-for-input-file
  (testing "resolving circuits for the example"
    (is (= 26040268800 (instructions-for-all-shelters (split-maps input-file-instructions))))))

(def example-grids
  ["###################"
   "#@#...#@....#@....#"
   "#.#.#.#.###.#.#####"
   "#...#.#.#.#.#.#...#"
   "#.#####.#.#.#.#.#.#"
   "#....S#...#S#...#S#"
   "###################"
   ""
   "#########################"
   "#@..#.#@....#@..#.#@....#"
   "#.###.#.#####.#.#.#####.#"
   "#.....#.#...#.#.#.#.#...#"
   "#####.#.#.###.###.#.#.###"
   "#....S#....S#....S#....S#"
   "#########################"
   ""
   "#########################"
   "#@..#...#@....#.#@......#"
   "#.#.#.#.#.#####.#.#.#####"
   "#.#...#.#.#.....#.#.....#"
   "#.#######.#.###.#.#####.#"
   "#...#...#.#...#.#.#...#.#"
   "#.#.#.###.###.#.#.###.#.#"
   "#.#....S#.....#S#...#..S#"
   "#########################"])

(deftest test-broadcast-for-first-example-region
  (testing "broadcasting instructions to the first example region"
    (is (= 21 (find-broadcast-instructions-for-shelters example-grid)))))

(deftest test-broadcast-for-all-example-regions
  (testing "broadcasting instructions to all example regions"
    (is (= (* 21 16 34) (broadcast-instructions-for-all-shelters (split-maps example-grids))))))

(deftest test-broadcast-for-input-file
  (testing "broadcasting instructions to all input file regions"
    (is (= 498387000 (broadcast-instructions-for-all-shelters (split-maps input-file-instructions))))))
