(def waypoints
  (cycle "roygbv"))

(def test-program1
  "roygbv")

(def test-program2
  "vbgyor")

(def test-program3
  "vvvvvv")

(def program
  (clojure.string/trim (slurp "input.txt")))

(defn execute-jump [waypoints color]
  [(->> (rest waypoints)
        (drop-while (complement #{color})))
   (->> (rest waypoints)
        (take-while (complement #{color}))
        count
        inc)])

(defn calc-distance [waypoints program]
  (last
   (reduce
    (fn [[way dist] color]
      (let [[way' dist-travelled] (execute-jump way color)]
        [way' (+ dist dist-travelled)]))
    [waypoints 0]
    program)))

;;;;;;
;; part2
;;;;;;

(def test-program4
  "vrvbvg")

(def test-program5
  "groovyyoyo")

(def test-program6
  "roygbvroygbvroygbv")

(defn program-per-color [prog]
  (merge
   ;; defaults
   {\r 0
    \o 0
    \y 0
    \g 0
    \b 0
    \v 0}
   (frequencies prog)))

(def distances-by-color
  ;;   654321
  {\r "rvbgyo"
   \o "orvbgy"
   \y "yorvbg"
   \g "gyorvb"
   \b "bgyorv"
   \v "vbgyor"})

(defn calc-distance-optimised [program]
  (loop [prog (program-per-color program)
         current-loc \r
         dist 0]
    (if (= 0 (reduce + (vals prog)))
      dist
      (let [dist-by-color (distances-by-color current-loc)
            max-dist-color
            (first (filter
                    (fn [color]
                      (> (prog color) 0))
                    dist-by-color))]
        (recur
         (update prog max-dist-color dec)
         max-dist-color
         (+ dist (- 6 (.indexOf (vec dist-by-color) max-dist-color))))))))

(comment
  ;; test
  (calc-distance waypoints test-program3)
  ;;35

  ;; part1
  (calc-distance waypoints program)
  ;;3268

  ;; part2
  (calc-distance-optimised program)
  ;; 5575
  )
