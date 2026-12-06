(require '[clojure.string :as str])

(def barcodes
  (->> (str/trim "input.txt")
       slurp
       str/split-lines))

(def test-barcodes
  (str/split-lines "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"))

(defn num-of-instructions [chars barcode]
  (loop [num (count chars)]
    (if (or (= (count barcode) num)
            (reduce
             (fn [seed i]
               (let [chs-at-index (->> (partition-all num barcode)
                                       (map vec)
                                       (map (fn [chunk] (get chunk i nil)))
                                       (filter chars))]
                 ;; checking if there is a clash of chars
                 ;; ? or index out of bound does not count
                 (if (or (empty? chs-at-index)
                         (apply = chs-at-index))
                   seed
                   (reduced false))))
             true
             (range num)))
      num
      (recur (inc num)))))

(defn min-instructions [barcode]
  (let [known-chars (set (remove #{\?} (set barcode)))]
    (if (empty? known-chars)
      1
      (num-of-instructions known-chars barcode))))

;; part2
(def long-barcode-test
  "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r")

(def long-barcode
  (str/join barcodes))

(comment
  ;; test
  (map (juxt identity min-instructions) test-barcodes)
  '(["rgbrgbrgbr" 3]
    ["?rv" 2]
    ["o??v???y" 5]
    ["??bg?v??" 4]
    ["??b?????" 1]
    ["???" 1])

  (reduce + (map min-instructions test-barcodes))
  ;;16

  (reduce + (map min-instructions barcodes))
  ;;7862

  ;;part2
  (min-instructions long-barcode-test)
  ;;16

  (min-instructions long-barcode)
  ;;1749

  )
