(ns com.day9.Day9
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.set :as set]
            [clojure.test :refer :all]
            [com.utils.InputParsing :refer :all]))

(def example-mainboard-small ["...#.."
                              "......"
                              "F...F."
                              "L..7.."
                              "......"
                              "...#.."])

(def example-mainboard-large [".........."
                              ".|.F..|..."
                              "..|....-.."
                              "...L.F-..J"
                              "L...#...-."
                              ".....-...|"
                              "..7#L..|.."
                              "|........."
                              "..||..-.-."
                              ".........."])

(def input-file-mainboard
  (str/split-lines (slurp (io/resource "com/day9/input.txt"))))

(def connection-map
  {[false false true  true]  \|   ;; top + bottom
   [true  true  false false] \-   ;; left + right
   [false true  false true]  \F   ;; right + bottom
   [false true  true  false] \L   ;; right + top
   [true  false false true]  \7   ;; left + bottom
   [true  false true  false] \J}) ;; left + top

(defn get-tile [board already-resolved pos]
  (or (already-resolved pos)
      (matrix->get-xy board pos)))

(defn can-resolve? [board already-resolved [x y]]
  (let [left   (get-tile board already-resolved [(dec x) y])
        right  (get-tile board already-resolved [(inc x) y])
        top    (get-tile board already-resolved [x (dec y)])
        bottom (get-tile board already-resolved [x (inc y)])

        ;; 1. Neighbors that ALREADY connect to [x y] (true = forced connection)
        must-connect
        [(contains? #{\- \F \L} left)
         (contains? #{\- \J \7} right)
         (contains? #{\| \7 \F} top)
         (contains? #{\| \J \L} bottom)]

        ;; 2. Neighbors that COULD still connect to [x y] (false = blocked / out-of-bounds / wrong pipe)
        can-connect
        [(contains? #{\- \F \L \.} left)
         (contains? #{\- \J \7 \.} right)
         (contains? #{\| \7 \F \.} top)
         (contains? #{\| \J \L \.} bottom)]]

    ;; Resolves if EITHER 2 neighbors already force a connection,
    ;; OR 2 directions are blocked leaving only 2 possible connections:
    (or (connection-map must-connect)
        (connection-map can-connect))))

(defn resolve-undefined [input-lines]
  (let [board      (create-matrix input-lines)
        unresolved (set (matrix->find-all board \.))
        resolved   (into {}
                         (map (fn [[v c]] [c v]))
                         (matrix->find-all-with-fmatching board #(not= % \.)))]
    (loop [resolved-pos   resolved
           unresolved-pos unresolved]
      (let [newly-resolved (into {}
                                 (keep (fn [pos]
                                         (when-let [res (can-resolve? board resolved-pos pos)]
                                           [pos res])))
                                 unresolved-pos)]
        (if (empty? newly-resolved)
          resolved-pos
          (recur (merge resolved-pos newly-resolved)
                 (set/difference unresolved-pos (set (keys newly-resolved)))))))))

;; same order as the connection-map keys: left, right, top, bottom
(def directions [[-1 0] [1 0] [0 -1] [0 1]])

(def tile-connections (set/map-invert connection-map))

(defn neighbour [pos direction]
  (mapv + pos direction))

;; :open  - neighbours a cell may still connect to
;; :links - neighbours a cell is connected to
;; :ends  - for both ends of a partial trace: [opposite-end tile-count]
(defn empty-grid [cells]
  {:open  (into {}
                (map (fn [pos] [pos (set (filter cells (map #(neighbour pos %) directions)))]))
                cells)
   :links (zipmap cells (repeat #{}))
   :ends  {}})

(defn block [grid a b]
  (-> grid
      (update-in [:open a] disj b)
      (update-in [:open b] disj a)))

(defn link
  "Connects a and b. Returns the new grid and the cells that have to be checked again."
  [grid a b]
  (let [[end-a size-a] (get-in grid [:ends a] [a 1])
        [end-b size-b] (get-in grid [:ends b] [b 1])
        size   (+ size-a size-b)
        linked (-> (block grid a b)
                   (update-in [:links a] conj b)
                   (update-in [:links b] conj a)
                   (assoc-in [:ends end-a] [end-b size])
                   (assoc-in [:ends end-b] [end-a size]))]
    [;; joining the two ends would close the loop before it contains every tile
     (if (< size (count (:links grid)))
       (block linked end-a end-b)
       linked)
     [a b end-a end-b]]))

(defn propagate
  "Applies the forced moves until nothing changes."
  [grid]
  (loop [grid  grid
         queue (vec (keys (:open grid)))]
    (if-let [pos (peek queue)]
      (let [queue   (pop queue)
            options (get-in grid [:open pos])
            other   (first options)
            needed  (- 2 (count (get-in grid [:links pos])))]
        (cond
          (nil? other) (recur grid queue)
          (zero? needed) (recur (block grid pos other) (conj queue pos other))
          (= needed (count options)) (let [[grid changed] (link grid pos other)]
                                       (recur grid (into queue changed)))
          :else (recur grid queue)))
      grid)))

(defn apply-tile [grid [pos tile]]
  (let [wanted (set (keep (fn [[direction connected?]]
                            (when connected? (neighbour pos direction)))
                          (map vector directions (tile-connections tile))))]
    (reduce #(block %1 pos %2)
            grid
            (remove wanted (get-in grid [:open pos])))))

(defn resolve-single-connected [input-lines]
  (let [known  (resolve-undefined input-lines)
        cells  (set/difference (matrix->all-locations (create-matrix input-lines))
                               (set (keys (filter #(= \# (val %)) known))))
        tiles  (filter #(tile-connections (val %)) known)
        solved (propagate (reduce apply-tile (empty-grid cells) tiles))]
    (into {}
          (map (fn [[pos linked]]
                 [pos (connection-map (mapv #(contains? linked (neighbour pos %)) directions))]))
          (:links solved))))

(def base-print-time
  {\| 2
   \- 3
   \F 5
   \7 7
   \L 11
   \J 13
   \# 0})

(defn position-factor [[x y]]
  (+ 1 y (* 1000 x)))

(defn tile-score [[pos ch]]
  (* (get base-print-time ch 0)
     (position-factor pos)))

(defn total-print-time [resolved-pos]
  (reduce-kv (fn [acc pos ch]
               (+ acc (tile-score [pos ch])))
             0
             resolved-pos))

(deftest test-resolve-circuits-small-example
  (testing "resolving circuits for the small example"
    (is (= 290521 (total-print-time (resolve-undefined example-mainboard-small))))))

(deftest test-resolve-circuits-large-example
  (testing "resolving circuits for the large example"
    (is (= 1853455 (total-print-time (resolve-undefined example-mainboard-large))))))

(deftest test-resolve-circuits-input-file
  (testing "resolving circuits for the input-file"
    (is (= 7988213261 (total-print-time (resolve-undefined input-file-mainboard))))))

(deftest test-resolve-single-connected-circuits-small-example
  (testing "resolving single connected circuits for the small example"
    (is (= 662985 (total-print-time (resolve-single-connected example-mainboard-small))))))

(deftest test-resolve-single-connected-circuits-large-example
  (testing "resolving single connected circuits for the large example"
    (is (= 2663193 (total-print-time (resolve-single-connected example-mainboard-large))))))

(deftest test-resolve-single-connected-circuits-input-file
  (testing "resolving single connected circuits for the input file example"
    (is (= 8711660565 (total-print-time (resolve-single-connected input-file-mainboard))))))
