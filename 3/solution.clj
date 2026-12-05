(require '[clojure.string :as str])

(def test-map1
  "#...#
.....
.....
.....
#...#")

(def test-map2
  "#.#.#
.....
#.#.#
.....
#.#.#")

(def test-map3
  "#####
#####
#####
#####
#####")

(def misty-forrest-map
  (slurp "input.txt"))

(defn tree-map [map]
  (mapv
   (partial mapv identity)
   (str/split-lines map)))

(defn all-tree-coors [map]
  (let [tmap (tree-map map)]
    (for [y (range (count tmap))
          x (range (count (first tmap)))
          :when (= \# (get-in tmap [y x]))]
      [y x])))

(defn pairs-from-coors [coors]
  (loop [fcoor (first coors)
         restcoors (rest coors)
         pairs []]
    (if-not fcoor
      pairs
      (recur
       (first restcoors)
       (rest restcoors)
       (into pairs (mapv (fn [scoor] [fcoor scoor]) restcoors))))))

(defn all-tree-squares [tree-coors]
  (let [squares (transient #{})
        coors? (set tree-coors)]
    (mapv
     (fn [row]
       (mapv
        (fn [[[ly lx :as lpair] [ry rx :as rpair]]]
          (let [side-length (- rx lx)
                bottom-left-corner [(+ ly side-length) lx]
                bottom-right-corner [(+ ly side-length) (+ lx side-length)]]
            (when (and (coors? bottom-left-corner)
                       (coors? bottom-right-corner))
              (conj! squares #{lpair rpair bottom-left-corner bottom-right-corner}))))
        (pairs-from-coors row)))
     ;; simplify: first two pairs in the same row
     (partition-by first tree-coors))
    (persistent! squares)))

;;;;;;
;; part2
;;;;;;

(defn all-tree-squares-part2 [tree-coors]
  (let [coors? (set tree-coors)]
    (into #{}
          (for [[[y1 x1 :as a] [y2 x2 :as b]] (pairs-from-coors tree-coors)
                :let [dy (- y2 y1)
                      dx (- x2 x1)]
                [oy ox] [[dx (- dy)] [(- dx) dy]]
                :let [c [(+ y1 oy) (+ x1 ox)]
                      d [(+ y2 oy) (+ x2 ox)]]
                :when (and (coors? c) (coors? d))]
            #{a b c d}))))

(def test-map4
  ".#...
....#
.....
#....
...#.")

(def test-map5
  "..#..
.....
#...#
.....
..#..")

;; between 1st and 3rd distance: y dist 4 x dist 2
;; calc 2nd [2 0] corner: y: 0+2=2, x: 0+4
;; calc 4nd [6 2] corner y: 4+2=6, x: 6-4(!)

(def test-map6
  "....#..
.......
#......
.......
......#
.......
..#....")

(def test-map7
  "..#....
....#..
.#....#
...#...
#....#.
..#....
....#..")

(def test-map8
  "#######
#######
#######
#######
#######
#######
#######")

(comment
  (count (all-tree-squares (all-tree-coors test-map1)))
  ;;1

  (count (all-tree-squares (all-tree-coors test-map2)))
  ;;5

  (count (all-tree-squares (all-tree-coors test-map3)))
  ;;30

  (count (all-tree-squares (all-tree-coors misty-forrest-map)))
  ;;371

  ;;part2
  (count (all-tree-squares-part2 (all-tree-coors test-map4)))
  ;;1

  (count (all-tree-squares-part2 (all-tree-coors test-map7)))
  ;;6

  (count (all-tree-squares-part2 (all-tree-coors test-map8)))
  ;; 196

  (count (all-tree-squares-part2 (all-tree-coors misty-forrest-map)))
  ;;1907

  )
