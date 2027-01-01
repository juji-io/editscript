(ns editscript.consumer
  (:require [editscript.core :as e]
            [editscript.pretty :as pretty]))

(defn -main []
  (let [a (find {:k {:age 31}} :k)
        b (find {:k {:age 32}} :k)
        s (e/diff a b)
        patched (e/patch a s)]
    (when-not (and (map-entry? patched) (= b patched)
                   (= 32 (e/locate patched [1 :age]))
                   (= (pretty/render-diff a b) (pretty/render-script a s)))
      (throw (js/Error. "Consumer round trip failed")))))

(set! *main-cli-fn* -main)
