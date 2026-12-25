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

;; Idea: every instruction is a linear equation over the location names.
;; An equation is a map {:terms {name coefficient} :c [x y]}, meaning
;;   sum of (coefficient * name) = [x y]
;; x and y always have the same coefficients, so one :terms map serves both.

(defn line->eq
  "Turns one instruction line into an equation."
  [line]
  (let [w (str/split (str/trim line) #" +")          ; split the line into words
        n (first w)                                  ; first word = the location being described
        nums #(mapv parse-long                       ; helper: "+17,-161" -> [17 -161]
                    (str/split (str/replace % "+" "") #","))] ; drop "+", split on ","
    (cond
      ;; "A is at x,y"  =>  A = [x y]
      (str/includes? line " is at ")
      {:terms {n 1}                                  ; 1*A
       :c (nums (w 3))}                              ; word 3 is "x,y"

      ;; "B is dx,dy from A"  =>  B - A = [dx dy]
      (str/includes? line " from ")
      {:terms (merge-with + {n 1} {(w 4) -1})        ; 1*B - 1*A (word 4 is A)
       :c (nums (w 2))}                              ; word 2 is "dx,dy"

      ;; "M is between A and B"  =>  2M - A - B = [0 0]
      :else
      {:terms (merge-with + {n 2} {(w 3) -1} {(w 5) -1}) ; merge-with adds up if A and B are the same name
       :c [0 0]})))

(defn substitute
  "Removes variable `v` from `eq` using pivot equation `p`, in which `v` has
   coefficient 1. In effect: eq - f*p, where f is the coefficient of `v` in eq."
  [eq v p]
  (if-let [f (get-in eq [:terms v])]                 ; does eq contain v? f = its coefficient
    {:terms (into {}
                  (remove (comp zero? val))          ; drop cancelled variables, including v
                  (merge-with +                      ; add coefficients name by name:
                              (:terms eq)            ;   eq terms
                              (update-vals (:terms p) #(* (- f) %)))) ;   plus -f * pivot terms
     :c (mapv - (:c eq) (map #(* f %) (:c p)))}      ; same operation on the constants: c - f*pc
    eq))                                             ; v not present: nothing to do

(defn add-eq
  "Adds one equation to `pivots`, a map {variable equation-solved-for-it}.
   Invariant: a pivot variable appears only in its own pivot equation."
  [pivots eq]
  (let [eq (reduce (fn [e v] (substitute e v (pivots v))) ; step 1: eliminate every variable
                   eq                                     ;   we already have a pivot for
                   (filter pivots (keys (:terms eq))))]
    (if-let [[v f] (first (:terms eq))]              ; step 2: pick any remaining variable v
      (let [p {:terms (update-vals (:terms eq) #(/ % f)) ; divide by f so v has coefficient 1
               :c (mapv #(/ % f) (:c eq))}]          ; ratios keep the result exact
        (assoc (update-vals pivots #(substitute % v p)) ; step 3: remove v from all older pivots
               v p))                                 ; and store the new pivot for v
      pivots)))                                      ; nothing left: equation was redundant

(defn resolve-location
  "Solves all instructions as linear equations and returns the [x y] of
   `target-id`, or nil if the equations do not determine it."
  [lines target-id]
  (let [pivots (->> lines
                    (remove str/blank?)              ; skip empty lines
                    (map line->eq)                   ; text -> equations
                    (reduce add-eq {}))              ; Gauss-Jordan, one equation at a time
        {:keys [terms c]} (get pivots target-id)]    ; the equation solved for the target
    (when (= [target-id] (keys terms))               ; solved only if no other unknown remains
      c)))                                           ; then the constant is its [x y]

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

(deftest test-input-file-task-2-for-shovel
  (testing "resolves target coordinates in input file"
    (is (= [11800 11207] (resolve-location input-file-instructions "SHOVEL")))))

(deftest test-input-file
  (testing "resolves target coordinates in input file"
    (is (= [11310 17924] (resolve-location input-file-instructions "X")))))