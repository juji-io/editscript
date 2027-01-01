;;
;; Copyright (c) Huahai Yang. All rights reserved.
;; The use and distribution terms for this software are covered by the
;; Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;; which can be found in the file LICENSE at the root of this distribution.
;; By using this software in any fashion, you are agreeing to be bound by
;; the terms of this license.
;; You must not remove this notice, or any other, from this software.
;;

(ns editscript.core
  (:require [editscript.edit :as e]
            [editscript.patch :as p]
            [editscript.diff.quick :as q]
            [editscript.diff.a-star :as a])
  #?(:clj (:import [editscript.edit EditScript]
                   [java.util IdentityHashMap])
     :cljr (:import [editscript.edit EditScript]
                   [System.Runtime.CompilerServices RuntimeHelpers])))

(defn diff
  "Create an editscript to represent the transformations needed to turn a
  Clojure data structure `a` into another Clojure data structure `b`.

  Traverse maps, vectors, lists, sets and map entries recursively. Map
  entries have fixed key and value slots at indices 0 and 1. Other values
  are atomic unless string diffing is enabled. A transition between an
  entry and an equal sequence requires a replacement for later edits.

  Each edit names a path in the state produced by the preceding edits.
  An empty path names the root. Use `get-edits` to obtain the edit vector
  and `locate` to inspect a path.

  Options in the last argument

  * `:algo` selects `:a-star` (default) for compact scripts or `:quick`
  for a fast traversal.

  * `:str-diff` chooses `:none` (default), `:line`, `:word` or `:character`.
  A word or line edit that would lose delimiters uses a replacement.

  * `:str-change-limit` sets the maximum fraction of original string units
  that can change (default 0.2). At or above this limit replace the string.

  * `:max-depth` limits edit paths to this many components (default nil).
  At the limit a changed value is replaced as a whole. Zero means root only.

  * `:vec-timeout` specifies a timeout in milliseconds (default `1000`),
  shared by nested vector, list, and string comparisons, as they have O(n^2)
  worst-case running time. A timeout triggers a replacement. Pass nil to
  disable the deadline."
  ([a b]
   (diff a b nil))
  ([a b {:keys [algo]
         :or   {algo :a-star}
         :as   opts}]
   (if (= algo :a-star)
     (a/diff a b opts)
     (q/diff a b opts))))

(defn patch
  "Apply the editscript `script` on `a` to produce `b`, assuming the
  script is the results of running  `(diff a b)`, such that
  `(= b (patch a (diff a b)))` is true"
  [a script]
  {:pre [(instance? editscript.edit.EditScript script)]}
  (p/patch-edits a (e/get-edits script)))

(def ^{:arglists '([edits])
       :doc      "Check if the given vector represents valid edits that can be turned
into an EditScript"}
  valid-edits? e/valid-edits?)

(def ^{:arglists '([this that])
       :doc      "Return a script that applies this script followed by that script."}
  combine e/combine)

(def ^{:arglists '([es])
       :doc      "Report the size of the editscript"}
  get-size e/get-size)

(def ^{:arglists '([es])
       :doc      "Report the edit distance of the editscript, i.e. number of
operations"}
  edit-distance e/edit-distance)

(def ^{:arglists '([es])
       :doc      "Report the edits of the editscript as a vector"}
  get-edits e/get-edits)

(def ^{:arglists '([es])
       :doc      "Report the number of additions in the editscript"}
  get-adds-num e/get-adds-num)

(def ^{:arglists '([es])
       :doc      "Report the number of deletes in the editscript"}
  get-dels-num e/get-dels-num)

(def ^{:arglists '([es])
       :doc      "Report the edits of replacements in the editscript"}
  get-reps-num e/get-reps-num)

(def ^{:arglists '([edits])
       :doc      "Create an EditScript instance from a vector of edits, like those
obtained through calling `get-edits` on an EditScript"}
  edits->script e/edits->script)

(defn- size-context
  []
  #?(:clj  (IdentityHashMap.)
     :cljs (js/WeakMap.)
     :cljr (volatile! {})))

(defn- cached-size
  [context data]
  #?(:clj  (.get ^IdentityHashMap context data)
     :cljs (.get context data)
     :cljr (some (fn [[candidate size]]
                   (when (identical? candidate data) size))
                 (get @context (RuntimeHelpers/GetHashCode data)))))

(defn- cache-size!
  [context data size]
  #?(:clj  (.put ^IdentityHashMap context data size)
     :cljs (.set context data size)
     :cljr (vswap! context update (RuntimeHelpers/GetHashCode data)
                   (fnil conj []) [data size]))
  size)

(declare data-nodes*)

(defn- collection-nodes
  ^long [type data]
  (loop [entries       (seq data)
         size          (long 1)
         previous      nil
         previous-size (long 0)
         previous?     false]
    (if entries
      (let [entry      (first entries)
            child      (if (= type :map)
                         (clojure.core/val entry)
                         entry)
            ^long child-size (if (and previous? (identical? previous child))
                               previous-size
                               (data-nodes* child))]
        (recur (next entries)
               (+ size child-size)
               child
               (long child-size)
               true))
      size)))

(defn- data-nodes*
  ^long [data]
  (let [type (e/get-type data)]
    (if (contains? #{:map :set :vec :lst :entry} type)
      (collection-nodes type data)
      1)))

(declare cached-data-nodes*)

(defn- cached-collection-nodes
  ^long [context type data]
  (loop [entries (seq data)
         size    (long 1)]
    (if entries
      (let [entry            (first entries)
            child            (if (= type :map)
                               (clojure.core/val entry)
                               entry)
            ^long child-size (cached-data-nodes* context child)]
        (recur (next entries)
               (+ size child-size)))
      size)))

(defn- cached-data-nodes*
  ^long [context data]
  (let [type (e/get-type data)]
    (if (contains? #{:map :set :vec :lst :entry} type)
      (if-some [cached (cached-size context data)]
        (long cached)
        (let [size (cached-collection-nodes context type data)]
          (cache-size! context data size)
          size))
      1)))

(defn data-nodes
  "Return the number of nodes of a piece of data."
  [data]
  (data-nodes* data))

(defn- lookup-member [value k missing]
  (if (sorted? value)
    ;; A tree lookup can fail before it has a chance to return missing.
    (try
      (get value k missing)
      #?@(:clj  [(catch ClassCastException _ missing)
                 (catch IllegalArgumentException _ missing)
                 (catch NullPointerException _ missing)]
          :cljr [(catch System.InvalidCastException _ missing)
                 (catch System.ArgumentException _ missing)
                 (catch System.NullReferenceException _ missing)]
          :cljs [(catch js/Error err
                   ;; cljs.core/compare throws a plain Error for mixed types.
                   (if (re-find #"^Cannot compare " (.-message err))
                     missing
                     (throw err)))]))
    (get value k missing)))

(defn locate
  "Look up an edit path in the supplied state. [] returns the state itself.
  Maps use keys and sets use members. Vectors, lists and map entries use
  zero-based indices. Return not-found (default nil) for a missing path,
  incompatible sorted key, invalid index or descent through a scalar.
  For a combined script, supply the state immediately before the edit
  being inspected."
  ([data path] (locate data path nil))
  ([data path not-found]
   (loop [value data, steps (seq path)]
     (if steps
       (let [k (first steps)
             missing (e/nada)
             child (case (e/get-type value)
                     (:map :set) (lookup-member value k missing)
                     (:vec :lst :entry)
                     (if (and (nat-int? k) (<= (long k) 2147483647))
                       (nth value k missing)
                       missing)
                     missing)]
         (if (identical? missing child)
           not-found
           (recur child (next steps))))
       value))))

(defn change-ratio
  "Approximate changed nodes divided by the original node count. Each
  operation contributes separately, so the result may exceed one."
  [origin editscript]
  (let [context     (size-context)
        origin-size (cached-data-nodes* context origin)
        edits       (get-edits editscript)
        last-delete (volatile! nil)
        changed     (reduce-kv
                      (fn [^long sum i [_ op v]]
                        (case op
                          (:r :+) (+ sum (cached-data-nodes* context v))
                          (:s :sw :sl) (inc sum)
                          :- (do (vreset! last-delete i) sum)))
                      0 edits)
        removed     (volatile! 0)]
    ;; Only deletions need the evolving state. Reuse the batch cursor so a
    ;; prefix of repeated deletions still takes a single pass.
    (when-some [i @last-delete]
      (if (zero? i)
        (vreset! removed (cached-data-nodes* context (locate origin (ffirst edits))))
        (p/patch-edits origin (subvec edits 0 (inc (long i)))
                       #(vswap! removed + (cached-data-nodes* context %)))))
    (double (/ (+ (long changed) (long @removed)) origin-size))))
