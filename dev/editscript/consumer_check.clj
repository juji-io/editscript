(ns editscript.consumer-check
  "Compile the public namespaces without pulling in the test runner (#38)."
  (:require [cljs.analyzer :as analyzer]
            [cljs.build.api :as cljs]))

(defn- check-warning [kind env info]
  (if (and (= kind :undeclared-var) (kind analyzer/*cljs-warnings*))
    (throw (ex-info (analyzer/error-message kind info) info))
    (analyzer/default-warning-handler kind env info)))

(defn -main [& _]
  (cljs/build "dev/editscript/consumer.cljs"
              {:main 'editscript.consumer
               :target :nodejs
               :output-to "out/consumer.js"
               :output-dir "out/consumer"
               :optimizations :none
               :cache-analysis false
               :warnings {:undeclared-var true}
               :warning-handlers [check-warning]}))
