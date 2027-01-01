;;
;; Copyright (c) Huahai Yang. All rights reserved.
;; The use and distribution terms for this software are covered by the
;; Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;; which can be found in the file LICENSE at the root of this distribution.
;; By using this software in any fashion, you are agreeing to be bound by
;; the terms of this license.
;; You must not remove this notice, or any other, from this software.
;;

(ns editscript.pretty-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :as test
             #?@(:cljs [:refer-macros [defspec] :include-macros true])]
            [clojure.test.check.properties :as prop
             #?@(:cljs [:include-macros true])]
            [editscript.core :as e]
            [editscript.correctness-test :as gen]
            [editscript.pretty :as p]
            [editscript.pretty.tree :as tree]))

(defn- projects? [a script b]
  (let [node (tree/annotate a script)]
    (and (= a (tree/before node))
         (= b (tree/after node) (e/patch a script))
         (= (= a b) (= :same (:op node))))))

(test/defspec tree-projections #?(:cljs 25 :cljr 25 :default 80)
  (prop/for-all [a gen/nested-data-gen b gen/nested-data-gen c gen/nested-data-gen]
    (every? true?
            (for [algo [:quick :a-star]
                  level [:none :character :word :line]
                  :let [opts {:algo algo :vec-timeout nil :str-diff level}
                        ab (e/diff a b opts)
                        bc (e/diff b c (assoc opts :algo (if (= algo :quick)
                                                          :a-star :quick)))]]
              (and (projects? a ab b)
                   (projects? a (e/combine ab bc) c)
                   (projects? a (e/combine ab (e/diff b a opts)) a))))))

(test/defspec shared-projections #?(:cljs 4 :cljr 4 :default 12)
  (prop/for-all [[a b] gen/shared-state-pair-gen]
    (every? #(projects? a (e/diff a b {:algo % :vec-timeout nil}) b)
            [:quick :a-star])))

(test/defspec successive-edits #?(:cljs 30 :cljr 30 :default 100)
  (prop/for-all [[a commands] gen/fuzz-edit-sequence-gen]
    (let [[b edits] (reduce (fn [[state edits] command]
                              (let [{:keys [edit target]}
                                    (gen/realize-fuzz-command state command)]
                                [target (conj edits edit)]))
                            [a []] commands)]
      (projects? a (e/edits->script edits) b))))

(test/defspec string-projections #?(:cljs 25 :cljr 25 :default 80)
  (prop/for-all [{:keys [level values] :as plan} gen/string-plan-gen]
    (let [units (map #(gen/generated-unit level %1 %2 false) (range) values)
          a (str/join (case level :character "" :word " " :line "\n") units)
          op (case level :character :s :word :sw :line :sl)
          script (e/edits->script [[[] op (gen/string-plan-edits plan)]])
          b (e/patch a script)]
      (and (projects? a script b)
           (every? #(projects? a (e/diff a b {:algo % :str-diff level
                                               :str-change-limit 0.99
                                               :vec-timeout nil}) b)
                   [:quick :a-star])))))

(deftest replay
  (doseq [[a edits b] [[[1 2 3 4] [[[0] :-] [[0] :-] [[0] :-]] [4]]
                       ['(0 1 2) [[[0] :+ :a] [[0] :+ :b] [[2] :-]] '(:b :a 1 2)]
                       [[0 1 2] [[[1] :-] [[1] :+ :a] [[0] :-] [[1] :r :b]] [:a :b]]
                       [[1] [[[0] :+ {}] [[0 :x] :+ false] [[0] :-]] [1]]
                       [{nil false} [[[nil] :-] [[nil] :+ nil]] {nil nil}]
                       [nil [[[] :r {:a []}] [[:a 0] :+ false]] {:a [false]}]
                       [{:a 1} [[[:a] :r 2] [[] :r false]] false]
                       [#{{:v 1} {:v 2}} [[[{:v 1} :v] :r 2] [[{:v 2}] :-]] #{}]
                       [#{{:v 1}} [[[{:v 1} :v] :r 2] [[{:v 2} :v] :r 3]] #{{:v 3}}]
                       [#{nil false} [[[false] :-] [[nil] :r false]] #{false}]
                       ["a b" [[[] :sw [1 [:r ["x"]]]] [[] :s [3 [:+ "!"]]]] "a x!"]
                       ["a\r\nb\n" [[[] :sl [2]]] "a\nb"]]]
    (let [script (e/edits->script edits)
          node (tree/annotate a script)]
      (is (projects? a script b) (pr-str [a edits b node]))
      (when (list? a) (is (list? (tree/after node))))))
  (let [a [{:n 1} {:large (vec (range 1000))}]
        node (tree/annotate a (e/diff a (assoc-in a [0 :n] 2) {:algo :quick}))]
    (is (= :same (get-in node [:children 1 :op])))
    (is (identical? (second a) (get-in node [:children 1 :value])))))

(defn- render [a edits]
  (p/render-script a (e/edits->script edits)))

(deftest layout
  (is (= "No changes." (p/render-diff nil nil)))
  (is (= "No changes." (render [1 2] [[[0] :-] [[0] :+ 1]])))
  (is (= "- nil\n+ false" (p/render-diff nil false)))
  (is (= "  [\n-  1\n-  2\n-  3\n   4]" (p/render-diff [1 2 3 4] [4])))
  (is (= "  (1\n-  2\n+  4\n   3)" (p/render-diff '(1 2 3) '(1 4 3))))
  (is (= "  #{1\n-   2\n+   3\n  }" (p/render-diff #{1 2} #{1 3})))
  (is (= "  {:user {\n-         :age 31\n+         :age 32\n          :name \"Ann\"}}"
         (p/render-diff {:user {:name "Ann" :age 31}} {:user {:name "Ann" :age 32}})))
  (is (= "  {\n-  nil false\n+  nil nil\n  }"
         (render {nil false} [[[nil] :-] [[nil] :+ nil]])))
  (is (= "- {}\n+ {:foo :bar}" (p/render-diff {} {:foo :bar} {:algo :a-star})))
  (is (= "  {\n+  :foo :bar\n  }" (p/render-diff {} {:foo :bar})))
  (is (= "- nil\n+ [\n+   123\n+   456\n+ ]" (p/render-diff nil [123 456] {:width 8})))
  (let [a (sorted-map-by #(compare %2 %1) :a 1 :b 2)]
    (is (= "  {:b 2\n-  :a 1\n+  :a 3\n  }" (p/render-diff a (assoc a :a 3)))))
  (is (= "  {:a 1\n-  2 3\n+  2 4\n  }"
         (p/render-diff (array-map :a 1 2 3) (array-map :a 1 2 4)))))

(defrecord Foo [x])
(defrecord Bar [x])

(deftest record-layout
  (let [a (->Foo 1)
        b (->Bar 1)
        opening #(first (str/split (pr-str %) #":" 2))
        script (e/edits->script [[[] :r b]])]
    (testing "the same fields retain distinct record tags when wrapped"
      (is (= (str "- " (opening a) "\n-   :x 1\n- }\n+ " (opening b) "\n+   :x 1\n+ }")
             (p/render-script a script {:width 8})))
      (is (= (str "- " (pr-str a) "\n+ " (pr-str b))
             (p/render-script a script {:width 200}))))
    (testing "a field edit retains the enclosing record"
      (let [edit (e/edits->script [[[:x] :r 2]])
            node (tree/annotate a edit)]
        (is (= (str "  " (opening a) "\n-   :x 1\n+   :x 2\n  }")
               (p/render-script a edit)))
        (is (= a (tree/before node)))
        (is (= (->Foo 2) (tree/after node)))))
    (testing "only deleting a declared field drops the tag"
      (let [extended (assoc a :extra 3)
            remove-key #(tree/annotate extended (e/edits->script [[[%] :-]]))]
        (is (= a (tree/after (remove-key :extra))))
        (is (= {:extra 3} (tree/after (remove-key :x))))
        (is (= extended (tree/before (remove-key :x))))))))

(deftest collapsing
  (let [a (vec (range 10)) b (assoc a 5 17)]
    (is (= "  [… 3 unchanged\n   3\n   4\n-  5\n+  17\n   6\n   7\n   … 2 unchanged]"
           (p/render-diff a b)))
    (is (= "  [… 5 unchanged\n-  5\n+  17\n   … 4 unchanged]"
           (p/render-diff a b {:context 0})))
    (is (not (str/includes? (p/render-diff a b {:context nil}) "unchanged")))
    (is (not (str/includes? (p/render-diff a (assoc a 2 :x 7 :y)) "unchanged"))))
  (let [a [[1 2 3 4 5 6] :before]]
    (is (not (str/includes? (p/render-diff a (assoc a 1 :after)) "5 6"))))
  (is (= "  [\"a…\"\n-  1\n+  2\n  ]"
         (p/render-diff ["a😀bbbb" 1] ["a😀bbbb" 2] {:width 8}))))

(deftest set-members
  (is (= "  #{\n-   {:v 1}\n+   {:v 2}\n  }"
         (p/render-diff #{{:v 1}} #{{:v 2}})))
  (is (= "  #{{\n-    :v 1\n+    :v 2\n    }}"
         (render #{{:v 1}} [[[{:v 1} :v] :r 2]])))
  (is (= "  #{\n-   {:v 1}\n    {:v 2}}"
         (render (sorted-set-by #(compare (:v %1) (:v %2)) {:v 1} {:v 2})
                 [[[{:v 1} :v] :r 2]])))
  (is (= "  #{\n-   1\n+   2\n-   3\n+   4\n  }"
         (p/render-diff #{1 3} #{2 4}))))

(deftest string-layout
  (is (= "  \"hello wor{+l+}d\""
         (p/render-diff "hello word" "hello world" {:str-diff :character})))
  (is (= "  \"one [-two-]{+fox+} three\""
         (render "one two three" [[[] :sw [1 [:r ["fox"]] 1]]])))
  (is (= "  \"a{+\\nx+}\\nb\""
         (render "a\nb" [[[] :sl [1 [:+ ["x"]] 1]]])))
  (is (= "  \"a[- -] b\"" (render "a  b" [[[] :sw [1 [:- 1] 1]]])))
  (is (= "- \"a\\r\\nb\\n\"\n+ \"a\\nb\"" (render "a\r\nb\n" [[[] :sl [2]]])))
  (is (= "- \"abcdefgh😀\"\n+ \"abcdefgh😃\""
         (p/render-diff "abcdefgh😀" "abcdefgh😃" {:str-diff :character})))
  (is (not (str/includes? (p/render-diff "x" "\u001b[31m") "\u001b"))))

(deftest preserve-target-delimiters
  (doseq [algo [:a-star :quick]
          [level a b] [[:word "a b" "a b "]
                       [:line "a\nb" "a\nb\n"]
                       [:line "a\nb" "a\r\nb"]]]
    (is (= (p/render-diff a b {:algo algo})
           (p/render-diff a b {:algo algo :str-diff level}))))
  (testing "a stored script only shows the changes it actually makes"
    (is (= "No changes." (render "a b" [[[] :sw [2]]])))))

(deftest public-api
  (let [a {:msg "hello word" :n 1}
        b {:msg "hello world" :n 2}
        opts {:algo :quick :str-diff :character}
        script (e/diff a b opts)
        plain (p/render-diff a b opts)
        colour (p/render-script a script {:color? true})]
    (is (= plain (p/render-script a (e/edits->script (e/get-edits script)))))
    (is (= plain (str/replace colour #"\x1b\[[0-9]+m" "")))
    (is (str/includes? colour "\u001b[32m{+l+}\u001b[0m"))
    (is (= (str colour "\n") (with-out-str (p/print-diff a b opts))))
    (is (= (str plain "\n") (with-out-str (p/print-script a script {:color? false}))))))

(deftest entry-layout
  (let [pair (first {:k 1})]
    (is (= "- #entry [:k 1]\n+ [:k 1]" (p/render-diff pair [:k 1])))
    (is (= "- [:k 1]\n+ #entry [\n+   :k\n+   1\n+ ]"
           (p/render-diff [:k 1] pair {:width 8})))
    (is (= "  #entry [\n    :k\n-   1\n+   2\n  ]"
           (p/render-diff pair (first {:k 2}))))
    (is (str/includes? (p/render-diff [pair 0] [pair 1]) "[#entry [:k 1]"))
    (is (str/includes? (p/render-diff {:a pair} {:a [:k 1]} {:max-depth 0})
                       "-   :a #entry ["))
    (is (str/includes? (p/render-diff (first {:a pair}) (first {:a [:k 1]})
                                      {:max-depth 0})
                       "-   #entry ["))))

(deftest added-map-key-order
  (testing "mixed keys retain first-edit order beyond the array map threshold"
    (let [ks (range 20)
          edits (conj (mapv (fn [k] [[k] :+ k]) ks) [[3] :r :updated])]
      (is (= (str "  {:z 0"
                  (str/join (for [k ks] (str "\n+  " k " " (if (= k 3) :updated k))))
                  "\n  }")
             (render {:z 0} edits)))))
  (testing "unfindable keys retain their position between other additions"
    (let [s (e/edits->script [[[nil] :+ 1] [[##NaN] :+ 2] [[false] :+ 3]])]
      (is (= [1 2 3] (mapv :value (:children (tree/annotate {} s)))))))
  (testing "sorted maps interleave additions in comparator order"
    (is (= "  {\n+  3 :c\n   2 :b\n+  1 :a\n  }"
           (render (sorted-map-by > 2 :b) [[[1] :+ :a] [[3] :+ :c]])))))

(deftest nan-key
  (is (str/includes? (render (array-map ##NaN 1) [[[:other] :+ 2]])
                     "##NaN 1"))
  (is (= "  {\n+  ##NaN 1\n  }" (p/render-diff {} (array-map ##NaN 1))))
  (let [a {:x 0}
        s (e/edits->script [[[##NaN] :+ 1] [[:x] :r 2]])]
    (is (str/includes? (p/render-script a s) "+  ##NaN 1"))
    (is (= [1 2] (sort (vals (tree/after (tree/annotate a s))))))))

(deftest comparator-equivalent-paths
  (let [a (sorted-map-by #(compare (str/lower-case %1) (str/lower-case %2)) "A" 1)
        edits [[["a"] :r 2] [["A"] :r 3] [["a"] :r 4]]]
    (is (= "  {\n-  \"A\" 1\n+  \"A\" 4\n  }" (render a edits)))
    (is (projects? a (e/edits->script edits) (assoc a "A" 4)))
    (is (= "  {\n-  \"A\" 1\n+  \"a\" 2\n  }"
           (render a [[["a"] :-] [["a"] :+ 2]]))))
  (let [old {:id 1 :v 1}
        new {:id 1 :v 2}
        a (sorted-set-by #(compare (:id %1) (:id %2)) old)
        b (conj (empty a) new)]
    ;; The comparator considers these sets equal. Inspect the stored values.
    (doseq [edits [[[[old :v] :r 2]]
                   [[[old] :-] [[new] :+ new]]
                   [[[] :r b]]]]
      (let [script (e/edits->script edits)
            tree (tree/annotate a script)]
        (is (sorted? (tree/after tree)))
        (is (= [old] (vec (tree/before tree))))
        (is (= [new] (vec (tree/after tree))))
        (is (not= "No changes." (p/render-script a script)))))
    (is (str/includes? (render {:s a} [[[] :r {:s b}]]) ":v 2"))
    (is (str/includes? (render a [[[{:id 1} :v] :r 2]]) ":v 2"))
    (is (= "No changes." (render a [[[old :v] :r 2] [[new :v] :r 1]])))))

(deftest sequence-bounds
  (doseq [value [nil false :v]]
    (is (projects? [] (e/edits->script [[[0] :r value]]) [value])))
  (is (= "  [\n+  nil\n  ]" (render [] [[[0] :r nil]])))
  (is (projects? [:x] (e/edits->script [[[0] :-] [[0] :r nil]]) [nil]))
  (doseq [edit [[[3] :+ :v] [[2] :r false] [[1] :-] [[2 :x] :r 1] [[-1] :+ nil]]]
    (is (thrown? #?(:clj Exception :cljr System.Exception :cljs :default)
                 (render [:a] [edit]))))
  (doseq [[edit expected] [[[[3] :+ nil] '(:a nil)]
                           [[[2] :r false] '(:a false)]
                           [[[1] :-] '(:a)]
                           [[[-1] :+ nil] '(nil :a)]]]
    (is (projects? '(:a) (e/edits->script [edit]) expected))))

(deftest partial-sequence-reversions
  (doseq [algo [:quick :a-star]
          as-sequence [vec #(apply list %)]]
    ;; Keep enough of the tail for A* to emit individual edits.
    (let [a (as-sequence [1 2 3 4 5])
          b (as-sequence [3 4 5])
          c (as-sequence [1 2 3 4 6])
          diff #(e/diff %1 %2 {:algo algo})
          script (e/combine (diff a b) (diff b c))]
      (is (projects? a script c))
      (is (= (p/render-diff a c) (p/render-script a script)))))
  (is (= (p/render-diff [1 2] [1 3])
         (render [1 2] [[[0] :-] [[0] :+ 1] [[1] :r 3]])))
  (is (= (p/render-diff [false nil :a] [false nil :b])
         (render [false nil :a] [[[0] :+ false] [[1] :-] [[1] :-]
                                 [[1] :+ nil] [[2] :r :b]]))))

(deftest independent-print-settings
  (testing "println realizes a lazy sequence of inline diffs"
    (let [diffs (map #(p/render-diff % "hello world" {:str-diff :character})
                     ["hello word"])]
      (is (= (with-out-str (println (list "  \"hello wor{+l+}d\"")))
             (with-out-str (println diffs))))))
  (testing "caller bindings cannot alter the printed values"
    (let [v (with-meta {:user/name ["Ann"]} {:source :test})]
      (is (= "- nil\n+ {:user/name [\"Ann\"]}"
             (binding [*print-readably* false
                       *print-meta* true
                       *print-dup* true
                       *print-namespace-maps* true
                       *print-length* 0
                       *print-level* 0]
               (render nil [[[] :r v]]))))))
  (let [a {[1 2] [[1 2]] :unchanged [1 2 3 4 5 6]}
        edits [[[[1 2]] :r [[1 3]]]]
        expected (render a edits)]
    (is (= expected (binding [*print-level* 1 *print-length* 1] (render a edits))))
    (is (str/includes? expected "[[1 3]]"))
    (is (not (str/includes? expected "5 6")))))

(deftest unsliceable-string-segments
  (doseq [[op ops b] [[:s [[:r "abc"]] "abc"]
                      [:s [[:- 2]] ""]
                      [:sw [[:r ["abc" "x"]]] "abc x"]
                      [:sl [[:- 4] [:+ ["b"]]] "b"]]]
    (let [script (e/edits->script [[[] op ops]])]
      (is (projects? "a" script b))
      (is (= (p/render-diff "a" b) (p/render-script "a" script))))))
