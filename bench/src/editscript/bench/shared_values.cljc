(ns editscript.bench.shared-values
  "Time a single changed leaf next to an identical large branch (#39)."
  (:require [editscript.core :as e]))

(defn- now []
  #?(:clj (/ (System/nanoTime) 1e6)
     :cljs (js/performance.now)))

(defn- sample [a b algo]
  (let [opts {:algo algo :vec-timeout nil}
        start (now)
        script (e/diff a b opts)
        elapsed (- (now) start)]
    (when-not (= b (e/patch a script))
      (throw (ex-info "Round trip failed" opts)))
    elapsed))

(defn -main [& _]
  (println "rows,algorithm,median-ms")
  (doseq [n [1000 10000 100000 1000000]
          :let [a {:a (mapv (fn [i] {:number i}) (range n))
                   :b {:message "Hello"}}
                b (assoc-in a [:b :message] "Hi!")]]
    (assert (identical? (:a a) (:a b)))
    (doseq [algo [:quick :a-star]]
      (dotimes [_ 3] (sample a b algo))
      (let [times (sort (repeatedly 7 #(sample a b algo)))]
        (println (str n "," (name algo) "," (nth times 3)))))))

#?(:cljs (set! *main-cli-fn* -main))
