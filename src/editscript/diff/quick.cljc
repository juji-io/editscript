;;
;; Copyright (c) Huahai Yang. All rights reserved.
;; The use and distribution terms for this software are covered by the
;; Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;; which can be found in the file LICENSE at the root of this distribution.
;; By using this software in any fashion, you are agreeing to be bound by
;; the terms of this license.
;; You must not remove this notice, or any other, from this software.
;;

(ns ^:no-doc editscript.diff.quick
  (:require [editscript.edit :as e]
            [editscript.util.common :as c
             #?@(:cljs [:include-macros true])]))

#?(:clj (set! *warn-on-reflection* true))
#?(:clj (set! *unchecked-math* :warn-on-boxed))
#?(:cljr (set! *warn-on-reflection* true))

(declare diff*)

(defn- diff-map
  [script path a b opts]
  (reduce-kv
    (fn [_ ka va]
      (let [path' (conj path ka)]
        (if (contains? b ka)
          (diff* script path' va (get b ka) opts)
          (diff* script path' va (e/nada) opts))))
    nil
    a)
  (reduce-kv
    (fn [_ kb vb]
      (when-not (contains? a kb)
        (diff* script (conj path kb) (e/nada) vb opts)))
    nil
    b))

(defn- diff-vec
  "Adjust the indices to have a correct editscript"
  [script path a b opts]
  (let [edits (c/vec-edits a b opts)]
    (if (= edits :timeout)
      (e/replace-data script path b)
      (reduce
        (fn [[^long ia ^long ia' ^long ib] op]
          (case op
            :- (do (diff* script (conj path ia') (get a ia) (e/nada) opts)
                   [(inc ia) ia' ib])
            :+ (do (diff* script (conj path ia') (e/nada) (get b ib) opts)
                   [ia (inc ia') (inc ib)])
            :r (do (diff* script (conj path ia') (get a ia) (get b ib) opts)
                   [(inc ia) (inc ia') (inc ib)])
            [(+ ia ^long op) (+ ia' ^long op) (+ ib ^long op)]))
        (transient [0 0 0])
        edits))))

(defn- diff-set
  [script path a b opts]
  (doseq [va a]
    (when-not (contains? b va)
      (diff* script (conj path va) va (e/nada) opts)))
  (doseq [vb b]
    (when-not (contains? a vb)
      (diff* script (conj path vb) (e/nada) vb opts))))

(defn- diff-entry
  [script path a b opts]
  (diff* script (conj path 0) (key a) (key b) opts)
  (diff* script (conj path 1) (val a) (val b) opts))

(defn- diff-lst
  [script path a b opts]
  (diff-vec script path (vec a) (vec b) opts))

(defn- diff-val
  [script path _ b]
  (if (= (e/get-type b) :nil)
    (e/delete-data script path)
    (e/replace-data script path b)))

(defn diff*
  [script path a b {:keys [str-diff]
                    :or   {str-diff :none}
                    :as   opts}]
  (when-not (e/same-data? a b)
    (cond
      (identical? a (e/nada)) (e/add-data script path b)
      (c/at-depth-limit? opts path) (diff-val script path a b)
      :else
      (case (e/get-type a)
        :entry (c/coll-case a b script path :entry #'diff-entry opts)
        :map (if (e/compatible-maps? a b)
               (c/coll-case a b script path :map #'diff-map opts)
               (diff-val script path a b))
        :vec (c/coll-case a b script path :vec #'diff-vec opts)
        :set (c/coll-case a b script path :set #'diff-set opts)
        :lst (c/coll-case a b script path :lst #'diff-lst opts)
        :str (if (= str-diff :none)
               (diff-val script path a b)
               (c/coll-case a b script path :str
                            #'editscript.util.common/diff-str opts))
        :val (diff-val script path a b)))))

(defn diff
  "Create an EditScript that represents the difference between `b` and `a`
  This algorithm is fast, but it does not attempt to generate an EditScript
  that is minimal in size"
  ([a b]
   (diff a b nil))
  ([a b opts]
   (let [script (e/edit-builder)
         opts (c/diff-options opts)]
     (diff* script [] a b opts)
     (e/persistent-script! script))))
