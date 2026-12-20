(require '[clojure.string :as str])

;; parse lines into series of variables and their coors or a function to get the coors
;; either go through the list n times until shovel is resolved
;; OR
;; order the list into topological order and pass it only once

(defn from-variable [y-coor x-coor]
  (fn from-variable' [location-memory variable]
    (let [[y x] (location-memory variable)]
      [(+ y y-coor)
       (+ x x-coor)])))

(defn between []
  (fn between' [location-memory var-left var-right]
    (let [left-var-record (location-memory var-left)
          right-var-record (location-memory var-right)]
      [(/ (apply + (map first [left-var-record right-var-record])) 2)
       (/  (apply + (map last [left-var-record right-var-record])) 2)])))

(defn parse-location-line [line]
  (let [tokenized-line (str/split line #"\s")
        line-variable (first tokenized-line)]
    (cond (str/includes? line "at")
          {:variable line-variable
           :y nil :x nil
           :line line
           :resolver (constantly (mapv Integer/parseInt (-> tokenized-line
                                                            last
                                                            (str/split #","))))
           :args []}
          (str/includes? line "from")
          {:variable line-variable
           :y nil :x nil
           :line line
           :resolver (apply from-variable (mapv Integer/parseInt (str/split (nth tokenized-line 2) #",")))
           :args [(last tokenized-line)]}

          (str/includes? line "between")
          {:variable line-variable
           :y nil :x nil
           :line line
           :resolver (between)
           :args
           (let [tokenized-line-reverse (reverse tokenized-line)]
             [(nth tokenized-line-reverse 2)
              (first tokenized-line-reverse)])}

          :else
          (throw (ex-info "Can not parse location line" {:line line})))))

(defn add-linear-equations
  "Attach a sparse equation row to each parsed location, preserving repeated definitions."
  [locs]
  (mapv (fn [{:keys [variable args resolver] :as loc}]
          (let [scale (case (count args)
                        (0 1) 1
                        2 2
                        (throw (ex-info "Unsupported location instruction" {:location loc})))
                coefficients (reduce #(update %1 %2 (fnil dec 0))
                                     {variable scale}
                                     args)
                ;; Evaluating at the origin isolates the constant; scaling clears midpoint fractions.
                rhs (apply resolver (constantly [0 0]) args)]
            (assoc loc :equation
                   {:coefficients (into {} (remove (comp zero? val)) coefficients)
                    :rhs (mapv #(* scale %) rhs)})))
        locs))

(def locations
  (->> (slurp "input.txt")
       str/trim
       str/split-lines
       (mapv parse-location-line)
       add-linear-equations))

(def test-locations
  (->> "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"
       str/split-lines
       (mapv parse-location-line)
       add-linear-equations))

(defn relevant-equations-for-obj
  "Return the location maps whose equations are connected to obj-name by shared variables."
  ([obj-name] (relevant-equations-for-obj obj-name locations))
  ([obj-name locs]
   (let [locs (vec locs)
         variables-by-row (mapv (fn [{:keys [variable equation]}]
                                 (or (seq (keys (:coefficients equation)))
                                     (when (some (complement zero?) (:rhs equation))
                                       [variable])))
                               locs)
         rows-by-variable (reduce-kv
                           (fn [index row variables]
                             (reduce #(update %1 %2 (fnil conj []) row)
                                     index
                                     variables))
                           {}
                           variables-by-row)]
     (loop [pending (list obj-name)
            seen-variables #{}
            seen-rows #{}]
       (if-let [[variable & remaining] (seq pending)]
         (if (contains? seen-variables variable)
           (recur remaining seen-variables seen-rows)
           (let [new-rows (remove seen-rows (rows-by-variable variable))]
             (recur (into remaining (mapcat variables-by-row) new-rows)
                    (conj seen-variables variable)
                    (into seen-rows new-rows))))
         (mapv locs (sort seen-rows)))))))

(defn- subtract-equation [row pivot factor]
  {:coefficients
   (reduce-kv (fn [coefficients variable coefficient]
                (let [value (-' (get coefficients variable 0) (*' factor coefficient))]
                  (if (zero? value)
                    (dissoc coefficients variable)
                    (assoc coefficients variable value))))
              (:coefficients row)
              (:coefficients pivot))
   :rhs (mapv #(-' %1 (*' factor %2)) (:rhs row) (:rhs pivot))})

(defn solve-location-for-obj
  "Solve for an object's [y x] with exact Gaussian elimination on its connected equations."
  ([obj-name] (solve-location-for-obj obj-name locations))
  ([obj-name locs]
   (let [rows (sort-by #(count (get-in % [:equation :coefficients]))
                       (relevant-equations-for-obj obj-name locs))
         pivots (reduce
                 (fn [pivots {:keys [equation line]}]
                   (loop [{:keys [coefficients rhs] :as row} equation]
                     (if (seq coefficients)
                       (let [variable (reduce #(if (neg? (compare %1 %2)) %1 %2)
                                              (keys coefficients))
                             factor (coefficients variable)]
                         (if-let [pivot (pivots variable)]
                           (recur (subtract-equation row pivot factor))
                           (assoc pivots variable
                                  {:coefficients (update-vals coefficients #(/ % factor))
                                   :rhs (mapv #(/ % factor) rhs)})))
                       (if (every? zero? rhs)
                         pivots
                         (throw (ex-info "Inconsistent location equations"
                                         {:object obj-name :line line :residual rhs}))))))
                 (sorted-map)
                 rows)
         ;; Start with object = 0 and eliminate its terms; the solution is the negated RHS.
         result (reduce (fn [row [variable pivot]]
                          (if-let [factor (get-in row [:coefficients variable])]
                            (subtract-equation row pivot factor)
                            row))
                        {:coefficients {obj-name 1} :rhs [0 0]}
                        pivots)]
     (if (empty? (:coefficients result))
       (mapv -' (:rhs result))
       (throw (ex-info "Location is not uniquely determined"
                       {:object obj-name
                        :free-variables (set (keys (:coefficients result)))}))))))

(defn topo-order-for-obj
  "Return a lazy sequence of definitions, with error entries for missing variables."
  [obj-name locs]
  (lazy-seq
   (let [locs-map (into {} (map (juxt :variable identity)) locs)]
     (letfn [(walk [pending visiting emitted]
               (lazy-seq
                (loop [pending pending
                       visiting visiting]
                  (when-let [[[variable loc] & remaining] (seq pending)]
                    (cond
                      loc
                      (cons loc (walk remaining
                                      (disj visiting variable)
                                      (conj emitted variable)))

                      (emitted variable)
                      (recur remaining visiting)

                      :else
                      (if-let [loc (locs-map variable)]
                        ;; Revisit this frame to emit the definition after its dependencies.
                        (recur (into (conj remaining [variable loc])
                                     (map vector)
                                     (reverse (:args loc)))
                               (conj visiting variable))
                        (cons {:variable variable
                               :y nil :x nil
                               :resolver nil
                               :args []
                               :error :missing-location-definition}
                              (walk remaining visiting (conj emitted variable)))))))))]
       (walk (list [obj-name]) #{} #{})))))

(defn resolve-location-lines [obj-name locs]
  (reduce
   (fn [mem loc]
     (let [new-mem (assoc mem (:variable loc)
                          (apply (:resolver loc) (cons mem (:args loc))))]
       (if-let [shovel-coors (new-mem obj-name)]
         (reduced shovel-coors)
         new-mem)))
   {} ;; memory
   locs))

(comment

  (resolve-location-lines "SHOVEL" (topo-order-for-obj "SHOVEL" test-locations))
  ;;[10185 13797]
  (resolve-location-lines "SHOVEL" (topo-order-for-obj "SHOVEL" locations))
  ;;[14770 18422]

  ;;part2
  ;;no idea what the elves are about, after fair amount of digging and talking a lot with an ai agent
  ;;i understand the steps here but would have struggled to implement by hand. part2 is ai assisted
  ;;solution
  (solve-location-for-obj "X")
  ;; [10783N 16349N] 10783,16349


  )
