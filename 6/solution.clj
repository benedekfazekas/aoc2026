(require '[clojure.string :as str])
(require '[clojure.set :as set])

(defn ->connections [manual]
  (->> (str/split-lines manual)
       (mapcat
        (fn [manual-line]
          (let [[light-l connected-lights] (str/split manual-line #"-")]
            (mapv (fn [connected-light] #{light-l connected-light}) (str/split connected-lights #",")))))
       (into #{})))

(def light-grid-manual
  (str/trim (slurp "input.txt")))

(def test-light-grid-manual
  "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")

(defn ->lights [connections]
  (into #{} (mapcat identity connections)))

;; (defn lights-with-n-connections [lights connections n]
;;   (filter
;;    (fn [light]
;;      ;; (println "light" light)
;;      (= n (count (filter #(set/subset? #{light} %) connections))))
;;    lights))

(defn lights-with-n-connections [lights-to-connected n]
  (map first (filter (fn [[_light connected]] (= n (count connected))) lights-to-connected)))

(defn lights->connected-lights [lights connections]
  (->> (map (fn [light] [light (->> (filter #(set/subset? #{light} %) connections)
                                    (map #(set/difference % #{light}))
                                    (map first)
                                    set)]) lights)
       (into {})))

(def test-lights-to-connected-lights
  (lights->connected-lights (->lights(->connections test-light-grid-manual))
                            (->connections test-light-grid-manual)))

(def lights-to-connected-lights
  (lights->connected-lights (->lights(->connections light-grid-manual))
                            (->connections light-grid-manual)))

(defn move-diagonally [lights-to-connected start-light connected-light-one connected-light-two]
  (let [new-start (first (set/difference
                          (set/intersection
                           (lights-to-connected connected-light-one)
                           (lights-to-connected connected-light-two))
                          #{start-light}))]
    (into [new-start] (set/difference (lights-to-connected new-start) #{connected-light-one connected-light-two}))))

(defn find-middle-light [lights-to-connected]
  (let [a-corner (first (lights-with-n-connections lights-to-connected 2))
        connected-to-corner (lights-to-connected a-corner)
        half-width (int (/ (int (/ (count (lights-with-n-connections lights-to-connected 3)) 4)) 2))]
    ;; (println "a-corner" a-corner "half-width" half-width)
    (first
     (reduce
      (fn [[light connected-one connected-two] _i]
        (move-diagonally lights-to-connected light connected-one connected-two))
      (apply (partial move-diagonally lights-to-connected a-corner) connected-to-corner)
      (range half-width)))))

;; part2
(defn walk-from-edge-to-edge-diagonally
  ([lights-to-connected an-edge-or-corner]
   (walk-from-edge-to-edge-diagonally
    lights-to-connected an-edge-or-corner (lights-to-connected an-edge-or-corner)))
  ([lights-to-connected an-edge-or-corner connected]
   (loop [current-light an-edge-or-corner
          connected connected
          x-coor 0
          y-coor 0
          path [[an-edge-or-corner y-coor x-coor]]]
     (let [[next-light connected-one connected-two]
           (apply (partial move-diagonally lights-to-connected current-light) connected)
           new-x (inc x-coor)
           new-y (inc y-coor)]
       (if (> 4 (count (lights-to-connected next-light)))
         (conj path [next-light new-y new-x])
         (recur
          next-light
          [connected-one connected-two]
          new-x
          new-y
          (conj path [next-light new-y new-x])))))))

(defn collect-light-coordinates
  "Return [light y x] entries, using corner as the origin.
  The corner's two neighbors determine the axes in arbitrary order."
  [lights-to-connected corner]
  (let [[down right] (seq (lights-to-connected corner))
        walk-edge
        (fn [edge-light inward-light y-step x-step]
          (loop [previous corner
                 current edge-light
                 inward inward-light
                 offset 1
                 result []]
            (if (= 2 (count (lights-to-connected current)))
              (conj result [current (* offset y-step) (* offset x-step)])
              (let [next-inward (first (disj (set/intersection
                                             (lights-to-connected current)
                                             (lights-to-connected inward))
                                            previous))
                    next-edge (first (disj (lights-to-connected current)
                                           previous next-inward))
                    path (walk-from-edge-to-edge-diagonally
                          lights-to-connected current
                          (disj (lights-to-connected current) previous))
                    shifted (map (fn [[light y x]]
                                   [light (+ y (* offset y-step))
                                    (+ x (* offset x-step))])
                                 path)]
                (recur current next-edge next-inward (inc offset)
                       (into result shifted))))))]
    (into (walk-from-edge-to-edge-diagonally lights-to-connected corner)
          (concat (walk-edge down right 1 0)
                  (walk-edge right down 0 1)))))

(defn light-matrix [lights-with-coordinates]
  (->> (collect-light-coordinates lights-to-connected-lights "1197")
       (sort-by last)
       (group-by second)
       (sort-by key)
       (mapv last)))

(defn print-light-matrix [light-matrix]
  (println (vec (cons "    " (mapv #(format "%4d" %) (range (count light-matrix))))))
  (mapv identity (map-indexed (fn [i line] (println (vec (cons (format "%4d" i) (mapv (comp #(format "%4d" %) Integer/parseInt first) line))))) light-matrix))
  :printed)


(comment
  "
4--9--2
|  |  |
1--6--5
|  |  |
3--8--7"

  (find-middle-light test-lights-to-connected-lights)
  ;;"6"

  (find-middle-light lights-to-connected-lights)
  ;;"1125"


  )
