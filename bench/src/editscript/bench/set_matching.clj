(ns editscript.bench.set-matching
  "Bounded experiment for #13. Only considers equal numbers of removed
  and added compound members in a root set. No changes to public diff."
  (:require [clojure.set :as set]
            [editscript.core :as e]))

(defn- stored-bytes [edits]
  (alength (.getBytes (pr-str edits) "UTF-8")))

(defn- baseline [a b]
  (e/diff a b {:algo :a-star :vec-timeout nil}))

(defn- member-edits [occupied a b]
  ;; The path must use the current member, including after a nested edit.
  (loop [member a, edits (seq (e/get-edits (baseline a b))), result []]
    (if-let [[path :as edit] (first edits)]
      (let [next-member (e/patch member (e/edits->script [edit]))]
        (when (and (seq path)
                   (or (nil? (next edits)) (not (contains? occupied next-member))))
          (recur next-member (next edits)
                 (conj result (assoc edit 0 (into [member] path))))))
      (when (= member b) result))))

(defn- assignments [pairs removed added]
  (if-let [x (first removed)]
    (for [y added
          :let [edits (get pairs [x y])]
          :when edits
          rest-edits (assignments pairs (next removed) (disj added y))]
      (into edits rest-edits))
    [[]]))

(defn- prototype [a b]
  (let [original (baseline a b)
        removed (set/difference a b)
        added (set/difference b a)]
    (or
      (when (and (not (or (sorted? a) (sorted? b)))
                 (= (count removed) (count added))
                 (<= 1 (count removed) 3)
                 (every? coll? (concat removed added)))
        (let [occupied (set/union a b)
              pairs (into {} (for [x removed y added]
                               [[x y] (member-edits occupied x y)]))
              [[cost best] [second-cost]]
              (sort-by first (map (juxt stored-bytes identity)
                                  (assignments pairs removed added)))]
          (when (and best (not= cost second-cost)
                     (< cost (stored-bytes (e/get-edits original))))
            (let [s (e/edits->script best)]
              (when (and (< (e/get-size s) (e/get-size original))
                         (= b (e/patch a s)))
                s)))))
      original)))

(defn- cases []
  (let [shared (set (range 20))
        a {:id 1 :age 31}
        b (assoc a :age 32)
        c (assoc b :id 2)
        occupied (conj shared b (assoc a :id 2))]
    [["singleton" #{a} #{b}]
     ["one" (conj shared a) (conj shared b)]
     ["successive" (conj shared a) (conj shared c)]
     ["collision" (conj occupied a) (conj occupied c)]
     ["ambiguous" (conj shared {:x 1 :y 1} {:x 2 :y 2})
      (conj shared {:x 1 :y 2} {:x 2 :y 1})]
     ["three" (into shared (map #(assoc a :id %) (range 3)))
      (into shared (map #(assoc b :id %) (range 3)))]
     ["over-budget" (into shared (map #(assoc a :id %) (range 4)))
      (into shared (map #(assoc b :id %) (range 4)))]]))

(defn- check [label a b]
  (let [ordinary (e/get-edits (baseline a b))
        candidate (e/get-edits (prototype a b))]
    (assert (= b (e/patch a (e/edits->script candidate))))
    (case label
      ("singleton" "one") (assert (= [[[{:id 1 :age 31} :age] :r 32]] candidate))
      "three" (assert (= 3 (count candidate)))
      "successive" (let [x (first (set/difference a b))
                         y (first (set/difference b a))
                         edits (member-edits (set/union a b) x y)]
                     (assert (= 2 (count edits)))
                     (assert (= ordinary candidate))
                     (assert (= b (e/patch a (e/edits->script edits)))))
      (assert (= ordinary candidate)))))

(defn- median-us [f a b]
  (let [sample #(let [start (System/nanoTime)]
                  (dotimes [_ 30] (f a b))
                  (/ (- (System/nanoTime) start) 30000.0))]
    (dotimes [_ 3] (sample))
    (nth (sort (repeatedly 7 sample)) 3)))

(defn -main [& _]
  (println "case,algorithm,bytes,median-us")
  (doseq [[label a b] (cases)]
    (check label a b)
    (doseq [[algo f] [["a-star" baseline] ["matching" prototype]]]
      (println (str label "," algo "," (stored-bytes (e/get-edits (f a b)))
                    "," (median-us f a b))))))
