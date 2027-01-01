(ns entry-sequence-bench
  "Default A* on vectors of native map entries."
  (:require [editscript.core :as e]))

(defn- sample [a b]
  (let [start (System/nanoTime)
        script (e/diff a b)
        elapsed (/ (- (System/nanoTime) start) 1e6)
        patched (e/patch a script)]
    (assert (and (= b patched) (every? map-entry? patched)))
    [elapsed (e/edit-distance script)]))

(defn -main [& _]
  (println "entries,changed,median-ms,edits")
  (let [m (zipmap (range 2000) (range 2000))
        a (vec m)]
    (doseq [n [100 500]]
      (let [b (vec (reduce #(update %1 %2 inc) m (range n)))]
        (assert (= (map key a) (map key b)))
        (dotimes [_ 3] (sample a b))
        (let [[ms edits] (nth (sort (repeatedly 7 #(sample a b))) 3)]
          (println (str (count a) "," n "," ms "," edits)))))))
