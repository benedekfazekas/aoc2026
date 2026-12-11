(require '[clojure.string :as str])

;; button functions

(defn const [value]
  (fn const* [v]
    (+ (* v 10) value)))

(defn multiplier [value]
  (fn multi* [v] (* v value)))

(defn divider [value]
  (fn div* [v] (int (/ v value))))

(defn replacer [value-from value-to]
  (fn repl* [v]
    (Integer/parseInt (str/replace (str v) value-from value-to))))

(defn oct []
  (fn oct* [v] (Long/parseLong (Long/toString v 8))))

(defn backspc []
  (fn bcks* [v] (int (/ v 10))))

(defn four-digit-limiter [button-fn]
  (fn limiter [v]
    (let [result (button-fn v)]
      (if (<= result 9999) result v))))

(defn ->button-fn [button-str]
  (let [second-char ((vec button-str) 1)
        third-char ((vec button-str) 2)]
    (cond (= 3 (count button-str))
          (four-digit-limiter (const (Integer/parseInt (str second-char))))

          (= \* second-char)
          (four-digit-limiter (multiplier (Integer/parseInt (str third-char))))

          (= \/ second-char)
          (divider (Integer/parseInt (str third-char)))

          (= \- third-char)
          (four-digit-limiter (replacer (str second-char) (str ((vec button-str) 4))))

          (= "[oct]" button-str)
          (four-digit-limiter (oct))

          (= "[bksp]" button-str)
          (backspc))))

(defn starter-button? [button-str]
  (or (= 3 (count button-str))
      (= \0 ((vec button-str) 1))))

(def avail-buttons
  (let [button-strs (-> (slurp "input.txt")
                        str/trim
                        (str/split #"\s"))
        starters (filter starter-button? button-strs)
        changers (remove starter-button? button-strs)]
    [(mapv (juxt identity ->button-fn) starters)
     (mapv (juxt identity ->button-fn) changers)]))

(def test-buttons
  (let [button-strs (str/split "[9] [*9] [/2] [1->9] [oct] [bksp]"  #"\s")
        starters (filter starter-button? button-strs)
        changers (remove starter-button? button-strs)]
    [(mapv (juxt identity ->button-fn) starters)
     (mapv (juxt identity ->button-fn) changers)]))

(defn all-variations-up-to-three-presses [[starters changers :as buttons]]
  (into
   (into
    (mapv vector starters)
    (for [a starters
          b (into starters changers)]
      [a b]));; two long
   (for [a starters
         b (into starters changers)
         c (into starters changers)]
     [a b c])) ;; three long
  )

(defn three-button-press-sum [buttons]
  (->> (all-variations-up-to-three-presses buttons)
       (mapv (fn [button-presses]
               (let [result ((apply comp (reverse (mapv last button-presses))) 0)]
                 ;;(println (mapv first button-presses) "result" result)
                 result)))
       set
       (reduce +)))

;; part2

(defn all-variations-for-num-of-presses [[starters changers :as buttons] p]
  (let [subsequent-presses (into starters changers)]
    (reduce (fn [prefixes _]
              (for [prefix prefixes
                    x subsequent-presses]
                (conj prefix x)))
            (map vector starters)
            (range (dec p)))))


(defn numbers-for-num-of-presses [buttons p]
  (->> (all-variations-for-num-of-presses buttons p)
       (mapv (fn [button-presses]
               (let [result ((apply comp (reverse (mapv last button-presses))) 0)]
                 ;;(println (mapv first button-presses) "result" result)
                 result)))
       set))

(require '[clojure.set :as set])

(defn distinct-numbers-up-to-p [buttons p]
  (reduce
   (fn [seed p']
     (set/union seed (numbers-for-num-of-presses buttons p')))
   #{}
   (map inc (range p))))

(defn apply-all-buttons-on-nums [nums [starters changers :as buttons]]
  (let [subsequent-presses (into starters changers)]
    (into nums (mapcat (fn [num] (map #((last %) num) subsequent-presses)) nums))))

(defn distinct-numbers-buttons [buttons]
  (reduce
   (fn [numbers _p]
     (let [numbers-for-next-level (apply-all-buttons-on-nums numbers buttons)]
       (if (= numbers numbers-for-next-level)
         (reduced numbers)
         numbers-for-next-level)))
   (distinct-numbers-up-to-p buttons 3)
   (drop 4 (range))))


(defn brute-force-distinct-numbers [buttons]
  (loop [p 2
         dist-numbers (distinct-numbers-up-to-p buttons 1)]
    (println "p" p)
    (let [dist-numbers-for-p (distinct-numbers-up-to-p buttons p)]
      (if (= dist-numbers dist-numbers-for-p)
        dist-numbers
        (recur
         (inc p)
         dist-numbers-for-p)))))


(comment
  ;;part1

  ;;test
  (three-button-press-sum test-buttons)
  ;;4268

  (three-button-press-sum avail-buttons)
  ;;14373
  ;;9835 too low
  ;;8256 too low

  ;; part2
  (reduce + (distinct-numbers-buttons test-buttons))
  ;;35332647

  (reduce + (distinct-numbers-buttons avail-buttons))
  ;;41386628

  )
