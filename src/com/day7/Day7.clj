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


;
; TASK 2
;
(defn parse-rule-fn
  "Parses a single instruction line into a rule closure: (fn [known] -> [id [x y]] or nil).
   Handles forward and inverse resolution automatically."
  [line]
  (let [trimmed (str/trim line)]
    (cond
      ;; Pattern 1: "A is at 10606,13707"
      (re-find #" is at " trimmed)
      (let [[_ id x y] (re-matches #"^(\S+) is at (-?\d+),(-?\d+)$" trimmed)
            coords     [(parse-long x) (parse-long y)]]
        (fn [known]
          (when-not (contains? known id)
            [id coords])))

      ;; Pattern 2: "B is +17,-161 from A"
      ;; Forward: dst = src + offset | Inverse: src = dst - offset
      (re-find #" from " trimmed)
      (let [[_ dst dx dy src] (re-matches #"^(\S+) is ([+-]?\d+),([+-]?\d+) from (\S+)$" trimmed)
            offset            [(parse-long dx) (parse-long dy)]]
        (fn [known]
          (cond
            (and (known src) (not (known dst))) [dst (mapv + (known src) offset)]
            (and (known dst) (not (known src))) [src (mapv - (known dst) offset)])))

      ;; Pattern 3: "SHOVEL is between F and C"
      ;; Midpoint: mid = (a + b) / 2 | Endpoints: a = 2*mid - b, b = 2*mid - a
      (re-find #" is between " trimmed)
      (let [[_ mid a b] (re-matches #"^(\S+) is between (\S+) and (\S+)$" trimmed)]
        (fn [known]
          (let [[ka kb km] (map known [a b mid])]
            (cond
              (and ka kb (nil? km)) [mid (mapv #(quot (+ %1 %2) 2) ka kb)]
              (and km ka (nil? kb)) [b   (mapv #(- (* 2 %1) %2) km ka)]
              (and km kb (nil? ka)) [a   (mapv #(- (* 2 %1) %2) km kb)])))))))

(defn parse-rules [lines]
  (->> lines
       (remove str/blank?)
       (mapv parse-rule-fn)))

(defn step-state
  "Runs all remaining rules against `known`.
   Returns [updated-known unfired-rules] so fired rules are pruned on future waves."
  [[known remaining-rules]]
  (let [evaluated (map (fn [rule-fn] [rule-fn (rule-fn known)]) remaining-rules)
        newly     (keep second evaluated)
        unfired   (mapv first (remove second evaluated))]
    [(into known newly) unfired]))

(defn resolve-location
  "Iteratively propagates coordinates wave-by-wave until `target-id` is found
   or no further progress can be made (fixed point)."
  [lines target-id]
  (let [rules (parse-rules lines)]
    (->> (iterate step-state [{} rules])
         (partition 2 1)
         (drop-while (fn [[[prev-known _] [curr-known _]]]
                       (and (not (contains? curr-known target-id))
                            (not= prev-known curr-known))))
         first
         second
         first
         (#(% target-id)))))

;; --- Tests ---
(def input-file-instructions
  (str/split-lines (slurp (io/resource "com/day7/input.txt"))))


(deftest test-parse-instructions
  (testing "dx dy for SHOVEL"
    (is (= [10185 13797] (resolve location-instructions "SHOVEL")))))

(deftest test-parse-instructions-for-input-file
  (testing "dx dy for SHOVEL in input file"
    (is (= [11800 11207] (resolve input-file-instructions "SHOVEL")))))

(deftest test-sample-instructions
  (testing "resolves SHOVEL on sample input"
    (is (= [10185 13797] (resolve-location location-instructions "SHOVEL")))))

(deftest test-derived-endpoint-and-reverse-offset
  (testing "infers missing endpoints and reverse offsets when not explicitly listed"
    (let [lines ["MID is between A and B"
                 "A is at 10,20"
                 "MID is at 15,30"
                 "C is +5,-5 from B"]]
      ;; B = 2*MID - A = [20 40], C = B + [5 -5] = [25 35]
      (is (= [20 40] (resolve-location lines "B")))
      (is (= [25 35] (resolve-location lines "C"))))))

;; DOES NOT WORK :(
(deftest test-input-file
  (testing "resolves target coordinates in input file"
    (let [shovel (resolve-location input-file-instructions "SHOVEL")
          x      (resolve-location input-file-instructions "X")]
      (println "SHOVEL:" shovel)
      (println "X:" x)
      (is (some? shovel)))))



