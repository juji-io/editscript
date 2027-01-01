;;
;; Copyright (c) Huahai Yang. All rights reserved.
;; The use and distribution terms for this software are covered by the
;; Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;; which can be found in the file LICENSE at the root of this distribution.
;; By using this software in any fashion, you are agreeing to be bound by
;; the terms of this license.
;; You must not remove this notice, or any other, from this software.
;;

(ns editscript.compatibility-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :as test
             #?@(:cljs [:refer-macros [defspec] :include-macros true])]
            [clojure.test.check.properties :as prop
             #?@(:cljs [:include-macros true])]
            [editscript.core :as e]
            [editscript.correctness-test :as gen]
            [editscript.edit :as edit]
            [editscript.patch :as patch]
            [editscript.pretty :as pretty]
            [editscript.pretty.tree :as tree]
            [editscript.util.common :as common]
            [editscript.util.index :as index]))

;; Generated with :quick on 0.8.0 (0692e0e) and the 0.9.0 development
;; revision (561f361). Both produced the same vectors. Only test replay.
(def saved-scripts
  [[[1 2 3 4] [[[0] :-] [[0] :-] [[0] :-]] [4]]
   [{} [[[:a] :+ false]] {:a false}]
   [{:x 1} [[[:x] :r nil]] {:x nil}]
   ["hello word" [[[] :s [9 [:+ "l"] 1]]] "hello world"]
   ["one two three" [[[] :sw [1 [:r ["fox"]] 1]]] "one fox three"]
   ["one\ntwo\nthree" [[[] :sl [1 [:r ["fox"]] 1]]] "one\nfox\nthree"]
   [42 [[[] :r [:x]]] [:x]]
   [{:x [1 2 3]} [[[:x 0] :-] [[:x 0] :-] [[:x 0] :+ 4] [[:x 1] :r 5]] {:x [4 5]}]])

(deftest replay-saved-scripts
  (doseq [[a edits b] saved-scripts]
    (is (e/valid-edits? edits))
    (let [script (e/edits->script edits)]
      (is (= b (e/patch a script)))
      (is (= edits (e/get-edits script)))
      (is (= b (tree/after (tree/annotate a script))))))
  (is (= "a\nb" (e/patch "a\r\nb\n" (e/edits->script [[[] :sl [2]]])))))

(deftest root-paths
  (doseq [[algo edits] [[:quick [[[:foo] :+ :bar]]]
                        [:a-star [[[] :r {:foo :bar}]]]]]
    (let [s (e/diff {} {:foo :bar} {:algo algo :vec-timeout nil})]
      (is (= edits (e/get-edits s)))
      (is (= {:foo :bar} (e/patch {} s))))))

(defn- entry [k v] (first (array-map k v)))

(defrecord LeftRecord [x y])
(defrecord RightRecord [x y])

(deftest record-type-transitions
  (let [a (->LeftRecord 1 2)
        b (->RightRecord 1 2)]
    (doseq [algo [:quick :a-star]
            [x y] [[a b] [a (->RightRecord 1 3)] [a {:x 1 :y 2}] [{:x 1 :y 2} b]
                   [(entry a 0) (entry b 0)] [(entry :k a) (entry :k b)]
                   [[(entry :k a)] [(entry :k b)]]]]
      (let [s (e/diff x y {:algo algo :vec-timeout nil})]
        (is (= y (e/patch x s)))
        (is (= y (tree/after (tree/annotate x s))))))))

(deftest deep-entry-payload
  (let [depth 10000
        deep (nth (iterate vector :v) depth)
        value (entry :k deep)
        s (e/diff nil value {:max-depth 0})
        restored (e/edits->script (e/get-edits s))
        combined (e/combine s (e/diff value nil {:max-depth 0}))]
    (is (= (+ depth 7) (e/get-size s) (e/get-size restored)))
    (is (identical? value (e/patch nil restored)))
    (is (nil? (e/patch nil combined)))))

(deftest bounded-entry-key-alignment
  (let [k (nth (iterate vector :k) 40000)
        a [(entry k 1)]
        b [(entry k 2)]
        s (e/diff a b {:max-depth 2 :vec-timeout nil})]
    (is (= [[[0 1] :r 2]] (e/get-edits s)))
    (is (identical? k (key (first (e/patch a s)))))))

(deftest deep-data-equality
  (let [nest (fn [wrap x] (nth (iterate wrap x) 4000))]
    (doseq [wrap [vector #(vector :prefix % :suffix) #(list %) #(hash-map :k %)]]
      (let [a (nest wrap 1)
            b (nest wrap 1)]
        (is (not (identical? a b)))
        (doseq [algo [:quick :a-star]]
          (is (empty? (e/get-edits (e/diff a b {:algo algo})))))
        (is (not (edit/same-data? a (nest wrap 2))))))
    (let [pair (nest vector (entry nil false))
          v (nest vector [nil false])]
      (is (not (edit/same-data? pair v)))
      (is (not (edit/same-data? v pair)))
      (is (edit/same-data? v (nest vector (list nil false)))))))

(deftest collection-equality
  (doseq [[a b] [[{} {:x nil}] [{:a nil} {:b nil}]
                 [(array-map :a nil :b false) (hash-map :b false :a nil)]
                 [[1 2] '(1 2)] [[1] '(1 2)] ['() []]
                 [[1 2] (subvec [0 1 2] 1)] [#{1 2} #{2 3}]
                 [{:a [1 2]} {:a '(1 2)}]]]
    (is (= (= a b) (edit/same-data? a b) (edit/same-data? b a))))
  ;; Both branches have work pending when the outer comparison finishes.
  (let [deep #(nth (iterate vector %) 100)]
    (is (not (edit/same-data? [(deep 0) (deep 2)] [(deep 1) (deep 2)])))))

(deftest sequence-offsets-do-not-reserve-map-keys
  (doseq [[a b] [[{:delta [1 2 3]} {:delta [2 3]}]
                 [{:delta [1 2]} {:delta [1 2 3]}]
                 [[{:delta [1 2 3]}] [{:delta [2 3]}]]
                 [(entry :k {:delta [0 1 2]}) (entry :k {:delta [1 2 3]})]]]
    (let [script (e/diff a b {:vec-timeout nil})]
      (is (= b (e/patch a script)))
      (is (= b (tree/after (tree/annotate a script)))))))

(deftest locate
  (let [a {nil [false (list #{nil false {:a (entry :x 3)}})]}]
    (is (identical? a (e/locate a [])))
    (is (nil? (e/locate nil [] :missing)))
    (is (= false (e/locate a [nil 0] :missing)))
    (is (nil? (e/locate a [nil 1 0 nil] :missing)))
    (is (= false (e/locate a [nil 1 0 false] :missing)))
    (is (= 3 (e/locate a [nil 1 0 {:a (entry :x 3)} :a 1])))
    (is (= :x (e/locate (entry :x nil) [0])))
    (is (nil? (e/locate (entry :x nil) [1] :missing)))
    (doseq [path [[:none] [nil 0 0] [nil -1] [nil :x] [nil 2147483648]
                  [nil 1 1] [nil 1 0 :missing] [nil 1 0 nil 0]]]
      (is (nil? (e/locate a path)))
      (is (= :missing (e/locate a path :missing))))
    (is (= :missing (e/locate (entry :x nil) [2] :missing)))))

(deftest locate-sorted-keys
  (doseq [xs [(sorted-map-by > 1 :x) (sorted-set-by > 1)]]
    (is (= :missing (e/locate xs [nil] :missing)))
    (is (nil? (e/locate xs [nil]))))
  (is (= :found (e/locate (sorted-map nil :found) [nil] :missing)))
  (doseq [xs [(sorted-map :a 1) (sorted-set :a)
              (sorted-map 1 false) (sorted-set 1)]]
    (is (nil? (e/locate xs ["missing"])))
    (is (= :missing (e/locate {:xs xs} [:xs "missing" :more] :missing))))
  (is (= false (e/locate (sorted-map :a false) [:a] :missing)))
  (is (= :a (e/locate (sorted-set :a) [:a] :missing)))
  (let [cmp #(compare (str %1) (str %2))]
    (is (= 42 (e/locate (sorted-map-by cmp 1 42) ["1"] :missing))))
  (let [cmp (fn [a b] (if (= :bad a)
                        (throw (ex-info "Comparator failed" {}))
                        (compare a b)))]
    (is (thrown? #?(:clj Exception :cljr System.Exception :cljs :default)
                 (e/locate (sorted-map-by cmp :a 1) [:bad] :missing)))))

(deftest entry-sequence-composition
  (doseq [algo [:quick :a-star]
          :let [diff #(e/diff %1 %2 {:algo algo :vec-timeout nil})
                pair (entry :a 1)]
          [a b c path] [[pair [:a 1] [:a 1 2] []]
                        [pair '(:a 1) '(:a) []]
                        [[:a 1] pair (entry :a 2) []]
                        [(entry :x pair) (entry :y [:a 1]) (entry :y [:a 1 2]) [1]]
                        [{:pair pair :flag 0} {:pair [:a 1] :flag 1}
                         {:pair [:a] :flag 1} [:pair]]
                        [[{:pair pair}] [{:pair [:a 1]}] [{:pair [:a 1 2]}] [0 :pair]]
                        [[{:pair [:a 1]} 0] [{:pair pair} 1] [{:pair (entry :a 2)} 1]
                         [0 :pair]]]]
    (let [first-step (diff a b)
          script (e/edits->script (e/get-edits (e/combine first-step (diff b c))))
          patched (e/patch a script)
          node (tree/annotate a script)]
      (is (= (map-entry? (e/locate b path))
             (map-entry? (e/locate (e/patch a first-step) path))
             (map-entry? (e/locate (tree/after (tree/annotate a first-step)) path))))
      (is (= a (tree/before node)))
      (is (= c patched (tree/after node)))
      (is (= (map-entry? (e/locate c path))
             (map-entry? (e/locate patched path))
             (map-entry? (e/locate (tree/after node) path))))
      (is (not= "No changes." (pretty/render-script a script)))
      (is (pos? (e/change-ratio a script))))))

(deftest entry-slots
  (doseq [algo [:quick :a-star]
          :let [diff #(e/diff %1 %2 {:algo algo :vec-timeout nil})]]
    (let [a (entry :user {:age 31})
          b (entry :user {:age 32})
          s (diff a b)
          node (tree/annotate a s)]
      (is (= :entry (edit/get-type a)))
      (is (= [[[1 :age] :r 32]] (e/get-edits s)))
      (is (= 4 (e/data-nodes a) (index/get-size (index/index a))))
      (is (= 0.25 (e/change-ratio a s)))
      (is (= (e/get-size (e/edits->script [[[] :r [:user {:age 32}]]]))
             (e/get-size (e/edits->script [[[] :r b]]))))
      (is (str/includes? (pretty/render-script a s) ":age 32"))
      (is (map-entry? (tree/before node)))
      (is (map-entry? (tree/after node)))
      (is (= b (tree/after node)))
      (is (= b (e/patch a s)))
      (is (map-entry? (e/patch a s)))
      (is (map-entry? (e/patch a (e/edits->script [[[] :r b]]))))
      (is (empty? (e/get-edits (diff a a)))))
    (doseq [[a b] [[(entry nil false) (entry false nil)]
                   [(entry [0] :k) (entry [1 2] :k)]
                   [(entry :a :b) (entry :b :a)]
                   [(first (sorted-map 1 :a)) (first (sorted-map 1 :b))]]]
      (let [s (diff a b)]
        (is (= b (e/patch a s)))
        (is (map-entry? (e/patch a s)))
        (is (not-any? (fn [[path op]] (and (= 1 (count path)) (#{:+ :-} op)))
                      (e/get-edits s)))))
    (let [a [(entry :x (entry :y [1 2]))]
          b [(entry :x (entry :y [2]))]
          c [(entry :x (entry :z [2 3]))]
          s (e/combine (diff a b) (diff b c))
          result (e/patch a (e/edits->script (e/get-edits s)))]
      (is (= c result))
      (is (map-entry? (first result)))
      (is (map-entry? (e/locate result [0 1]))))
    (is (= [[[:x :age] :r 32]]
           (e/get-edits (diff {:x {:age 31}} {:x {:age 32}}))))
    (is (not (map-entry? (e/patch [0 1] (diff [0 1] [0 2])))))))

(deftest large-entry-sequence
  (let [m (zipmap (range 2000) (range 2000))
        a (vec m)
        b (vec (reduce #(update %1 %2 inc) m (range 500)))
        clock (volatile! 0)
        ;; Give the default deadline a deterministic budget of clock checks.
        ;; A full search of the sequence frontier exhausts it.
        s (with-redefs [common/current-time #(vswap! clock inc)] (e/diff a b))
        patched (e/patch a s)]
    (is (= 500 (e/edit-distance s)))
    (is (every? (fn [[[i slot :as path] op v]]
                  (and (= 2 (count path)) (= slot 1) (= op :r)
                       (= v (val (nth b i)))))
                (e/get-edits s)))
    (is (= b patched))
    (is (every? map-entry? patched))
    (is (= [[[] :r b]] (e/get-edits (e/diff a b {:vec-timeout 0}))))))

(deftest entry-sequence-alignment
  (doseq [wrap [identity #(apply list %)]]
    (let [a (wrap [(entry :old 0) (entry nil {:x 1}) (entry false 3)])
          b (wrap [(entry nil {:x 2}) (entry false 3) (entry :new 4)])
          s (e/diff a b {:vec-timeout nil})
          patched (e/patch a s)]
      (is (= [[[0] :-] [[0 1 :x] :r 2] [[2] :+ (entry :new 4)]]
             (e/get-edits s)))
      (is (= b patched (tree/after (tree/annotate a s))))
      (is (every? map-entry? patched)))
    (let [a (wrap [(entry :k 1) (entry :k 2) (entry :k 3)])
          b (wrap [(entry :k 2) (entry :k 3)])]
      (is (= [[[0] :-]] (e/get-edits (e/diff a b)))))
    (let [a (wrap [(entry :k "hello word")])
          b (wrap [(entry :k "hello world")])
          edits #(e/get-edits (e/diff a b {:str-diff :character :max-depth %}))]
      (is (= [[[0 1] :s [9 [:+ "l"] 1]]] (edits nil)))
      (is (= [[[0 1] :r "hello world"]] (edits 2)))
      (is (= [[[0] :r (first b)]] (edits 1))))))

(deftest exact-string-targets
  (doseq [algo [:quick :a-star]
          [level a b] [[:word "a b" "a b "] [:word "one two" "one  two  "]
                       [:line "a\nb" "a\nb\n"] [:line "a\nb" "a\r\nb"]
                       [:line "a\nb" "a\nb\n\n"]]]
    (let [s (e/diff a b {:algo algo :str-diff level})
          c (str b "x")
          more (e/diff b c {:algo algo :str-diff :character})]
      (is (= b (e/patch a s)))
      (is (= c (e/patch a (e/combine s more))))
      (is (= {:v b} (e/patch {:v a} (e/diff {:v a} {:v b}
                                              {:algo algo :str-diff level})))))))

(deftest deletion-sizes
  (doseq [a [[1 [2 3] 4] '(1 [2 3] 4)]]
    (is (= (double (/ 4 6))
           (e/change-ratio a (e/edits->script [[[0] :-] [[0] :-]])))))
  (let [a {:v [1]} b {:v [[1 2] 1]} c {:v [1]}
        opts {:algo :quick}]
    (is (= 2.0 (e/change-ratio a (e/combine (e/diff a b opts) (e/diff b c opts))))))
  (is (= 1.0 (e/change-ratio [1 2] (e/edits->script [[[] :-]])))))

(deftest missing-deletions
  (is (= 0.0 (e/change-ratio (sorted-map :x 1) (e/edits->script [[["x"] :-]]))))
  (doseq [[a k] [[{:a nil} :a] [{:a false} :a] [#{nil} nil] [#{false} false]]]
    (let [del [[k] :-]]
      (is (= 0.0 (e/change-ratio (empty a) (e/edits->script [del]))))
      (is (= 0.5 (e/change-ratio a (e/edits->script [del del]))))))
  (let [ratio #(e/change-ratio '([1 2]) (e/edits->script %))]
    (is (= 0.0 (ratio [[[7] :-]])))
    (is (= 0.75 (ratio [[[-1] :-]])))
    (is (= 0.75 (ratio [[[0] :r [1 2]] [[7] :-]])))
    (is (= 1.5 (ratio [[[0] :r [1 2]] [[-1] :-]])))))

(test/defspec deletion-ratio-reference #?(:cljs 25 :cljr 25 :default 100)
  (prop/for-all [[a commands] gen/fuzz-edit-sequence-gen]
    (let [[_ edits total]
          (reduce (fn [[state edits sum] command]
                    (let [{:keys [edit target]} (gen/realize-fuzz-command state command)
                          [path op v] edit
                          value (if (= :- op) (reduce patch/vget state path) v)]
                      [target (conj edits edit) (+ sum (e/data-nodes value))]))
                  [a [] 0] commands)]
      (= (double (/ total (e/data-nodes a)))
         (e/change-ratio a (e/edits->script edits))))))

(deftest depth-limit
  (doseq [algo [:quick :a-star]]
    (is (thrown? #?(:clj Exception :cljr System.Exception :cljs :default)
                 (e/diff 1 2 {:algo algo :max-depth -1})))
    (doseq [[a b] [[{:x {:y [1 2]}} {:x {:y [1 3]}}]
                   [(entry :x {:n 1}) (entry :x {:n 2})]
                   [[1 2] [2 3]] ['(1 2) '(2)] [#{1 2} #{1 3}]
                   ["hello word" "hello world"] [[:a "hello word"] [:a "hello world"]]]
            limit [0 1 2]]
      (let [opts {:algo algo :max-depth limit :str-diff :character}
            script (e/diff a b opts)]
        (is (= b (e/patch a script)))
        (is (every? (fn [[path op]]
                      (and (<= (count path) limit)
                           (or (< (count path) limit) (#{:+ :- :r} op))))
                    (e/get-edits script)))
        (when (zero? limit)
          (is (= [[[] :r b]] (e/get-edits script))))))))

(deftest bounded-index
  (let [shared [[0 1]]
        root (index/index [shared [shared]] (index/index-context 3))
        [direct nested] (index/get-children root)
        deeper (index/get-first nested)]
    ;; The same object has different metadata at different depths.
    (is (= 4 (index/get-size direct)))
    (is (= 2 (index/get-size deeper)))
    (is (nil? (index/get-children (index/get-first deeper)))))
  (let [deep (nth (iterate vector 0) 5000)
        a {:shared deep :k 0}]
    (doseq [b [(assoc a :k 1) (assoc a :k 1 :other 2)]]
      (let [s (e/diff a b {:max-depth 1})]
        (is (= b (e/patch a s)))
        (is (identical? deep (:shared (e/patch a s)))))))
  (let [a {:k {:v "hello word"} :shared false}
        b (assoc-in a [:k :v] "hello world")
        edits #(e/get-edits (e/diff a b {:max-depth % :str-diff :character}))]
    (is (= [[[:k] :r (:k b)]] (edits 1)))
    (is (= [[[:k :v] :r "hello world"]] (edits 2)))
    (is (= :s (second (first (edits 3)))))))

(deftest single-changed-map-value
  (let [shared (vec (range 1000))]
    (doseq [k [nil false :k]
            [old new] [[[1 2 3] [3 4]]
                       [nil {:a false}]
                       ["hello word" "hello world"]
                       [(entry :x 1) (entry :x 2)]]]
      (let [a {:shared shared k old}
            b (assoc a k new)
            opts {:str-diff :character :vec-timeout nil}
            script (e/diff a b opts)]
        (is (= b (e/patch a script)))
        (is (identical? shared (:shared (e/patch a script))))
        (is (= (mapv #(update % 0 (fn [path] (into [k] path)))
                      (e/get-edits (e/diff old new opts)))
               (e/get-edits script)))))
    (doseq [b [{:shared shared :new 2} {:shared [] :old 2}
               {:shared shared :old 2 :new nil}]]
      (let [a {:shared shared :old 1}]
        (is (= b (e/patch a (e/diff a b))))))))

(test/defspec nested-entry-round-trip #?(:cljs 25 :cljr 25 :default 100)
  (prop/for-all [k gen/nested-data-gen a gen/nested-data-gen b gen/nested-data-gen]
    (let [x (entry k (entry false a))
          y (entry k (entry false b))]
      (every? (fn [algo]
                (let [s (e/diff x y {:algo algo :vec-timeout nil})
                      v (e/patch x (e/edits->script (e/get-edits s)))]
                  (and (= y v)
                       (map-entry? v) (map-entry? (val v))
                       (= (e/data-nodes y) (index/get-size (index/index y)))
                       (= y (tree/after (tree/annotate x s))))))
              [:a-star :quick]))))
