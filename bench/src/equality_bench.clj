(ns equality-bench
  "Compare equal, independently allocated vectors with and without entry checks."
  (:require [editscript.core :as core]
            [editscript.edit :as edit]))

(defn- empty-diff? [a b]
  (empty? (core/get-edits (core/diff a b {:algo :quick}))))

(defn- median-ms [f a b]
  (let [sample (fn []
                 (let [start (System/nanoTime)
                       result (f a b)
                       elapsed (- (System/nanoTime) start)]
                   (assert result)
                   (/ elapsed 1e6)))]
    (dotimes [_ 7] (sample))
    (nth (sort (repeatedly 11 sample)) 5)))

(defn -main [& _]
  (println "row,equality-ms,same-data-ms,quick-diff-ms")
  (doseq [[label row] [["pair" (fn [i] [i (inc i)])]
                       ["entry" (fn [i] (first (array-map i (inc i))))]
                       ["map" (fn [i] {:id i :value (inc i)})]]]
    (let [a (mapv row (range 200000))
          b (mapv row (range 200000))]
      (assert (not (identical? (first a) (first b))))
      (println (str label "," (median-ms = a b)
                    "," (median-ms edit/same-data? a b)
                    "," (median-ms empty-diff? a b))))))
