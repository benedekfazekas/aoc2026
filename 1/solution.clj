(require '[clojure.string :as str])

(def test-ids
  "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76")

(defn parse-ids [idstring]
  (mapv Integer/parseInt (str/split-lines idstring)))

(def parsed-test-ids
  (parse-ids test-ids))

(def parsed-ids
  (parse-ids (slurp "input.txt")))

(defn sort-by-commonness [ids]
  (->> (sort ids)
       (partition-by identity)
       (map (juxt first count))
       (sort-by last)))

(defn calc-result [sorted-ids]
  (->> (take 3 sorted-ids)
       (map first)
       (apply *)))

(defn find-gizmos-contraptions-apparatuses [ids]
  (->> (sort-by-commonness ids)
       reverse
       calc-result))

;; part2

(defn find-thingamabobs-thingamajigs-screws [ids]
  (calc-result (sort-by-commonness ids)))

(comment
  (find-gizmos-contraptions-apparatuses parsed-test-ids)
  ;; 186276
  (find-gizmos-contraptions-apparatuses parsed-ids)
  ;;66505852

  ;;part2
  (find-thingamabobs-thingamajigs-screws parsed-test-ids)
  ;;193050
  (find-thingamabobs-thingamajigs-screws parsed-ids)
  ;;192262290

  )
