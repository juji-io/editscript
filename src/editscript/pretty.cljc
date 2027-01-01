;;
;; Copyright (c) Huahai Yang. All rights reserved.
;; The use and distribution terms for this software are covered by the
;; Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;; which can be found in the file LICENSE at the root of this distribution.
;; By using this software in any fashion, you are agreeing to be bound by
;; the terms of this license.
;; You must not remove this notice, or any other, from this software.
;;

(ns editscript.pretty
  "Human-readable changes between values or from a stored EditScript."
  (:require [clojure.string :as str]
            [editscript.core :as e]
            [editscript.edit :as edit]
            [editscript.pretty.tree :as tree]))

(def ^:private entry-tag "#entry ")

(def ^:private delimiters
  {:entry [(str entry-tag "[") "]"]
   :vec ["[" "]"] :lst ["(" ")"] :map ["{" "}"] :set ["#{" "}"]})

(defn- escaped [value]
  ;; pr-str leaves some control characters (including ESC) unescaped.
  (str/replace (pr-str value) #"[\x00-\x1f\x7f-\x9f]"
               (fn [s]
                 (let [code #?(:cljs (.charCodeAt s 0)
                               :default (int (first s)))
                       digits "0123456789abcdef"]
                   (str "\\u00" (nth digits (quot code 16)) (nth digits (mod code 16)))))))

(defn- printable [value]
  (let [s (escaped value)]
    (if (map-entry? value) (str entry-tag s) s)))

(defn- preview [value width]
  (let [s (binding [*print-length* 4 *print-level* 2] (printable value))]
    (if (<= (count s) width)
      s
      (let [end (max 0 (- width (if (string? value) 2 1)))
            prefix (subs s 0 end)]
        (str (str/replace prefix #"[\uD800-\uDBFF]$" "") "…"
             (when (and (string? value) (pos? end)) "\""))))))

(defn- ordered [items key-fn]
  (try
    (vec (sort-by key-fn items))
    (catch #?(:clj Exception :cljr System.Exception :cljs :default) _
      items)))

(defn- member [node]
  (if (= :add (:op node)) (:value node) (tree/before node)))

(defn- group-pair [children]
  (let [[del & more-dels] (filter #(= :del (:op %)) children)
        [add & more-adds] (filter #(= :add (:op %)) children)
        type (edit/get-type (:value del))]
    (if (and del add (not more-dels) (not more-adds)
             (delimiters type) (= type (edit/get-type (:value add))))
      (into [] (mapcat #(case (:op %) :del [del add] :add [] [%])) children)
      children)))

(defn- ordered-children [{:keys [type children sorted-base]}]
  (if sorted-base
    children
    (case type
      :map (ordered children :key)
      :set (group-pair (ordered children member))
      children)))

(defn- with-context
  "Keep the ends of each run of unchanged siblings adjacent to a change."
  [children context]
  (if (nil? context)
    children
    (let [n (count children)]
      (loop [i 0 out []]
        (if (= i n)
          out
          (if (= :same (:op (nth children i)))
            (let [end (loop [j i]
                        (if (and (< j n) (= :same (:op (nth children j))))
                          (recur (inc j))
                          j))
                  left (if (zero? i) i (min end (+ i context)))
                  right (if (= end n) end (max left (- end context)))]
              (recur end (-> (into out (subvec children i left))
                             (cond-> (< left right)
                               (conj {:op :gap :size (- right left)}))
                             (into (subvec children right end)))))
            (recur (inc i) (conj out (nth children i)))))))))

(defn- colour [color? op s]
  (if (and color? (#{:del :add} op))
    (str (if (= op :del) "\u001b[31m" "\u001b[32m") s "\u001b[0m")
    s))

(defn- inline-string [segments color?]
  (str "\"" (str/join
             (for [[kind s] segments
                   :let [quoted (printable s)
                         text (subs quoted 1 (dec (count quoted)))]]
               (case kind
                 :same text
                 :del (colour color? kind (str "[-" text "-]"))
                 :add (colour color? kind (str "{+" text "+}")))))
       "\""))

(defn- key-prefix [key] (str (printable key) " "))

(defn- record-opening [s]
  ;; Keep the runtime's spelling of the record tag, including its namespace.
  (or (re-find #"^#[^{]+\{" s) "{"))

(defn- value-lines
  "Wrap a whole addition or deletion at collection boundaries. A scalar
  may exceed the soft width. Every line retains the edit marker."
  [op prefix value width]
  (let [type (if (record? value) :map (edit/get-type value))
        s (printable value)
        [open close] (delimiters type)]
    (if (and open (seq value) (> (+ (count prefix) (count s)) width))
      (let [open (if (record? value) (record-opening s) open)
            indent (apply str (repeat (count prefix) " "))
            child-indent (str indent "  ")]
        (concat [[op (str prefix open)]]
                (mapcat (fn [item]
                          (if (= :map type)
                            (value-lines op (str child-indent (key-prefix (key item)))
                                         (val item) width)
                            (value-lines op child-indent item width)))
                        value)
                [[op (str indent close)]]))
      [[op (str prefix s)]])))

(declare lines)

(defn- collection-lines [node prefix {:keys [context] :as opts}]
  (let [[open close] (delimiters (:type node))
        record (:record-base node)
        open (if record
               (binding [*print-length* 0] (record-opening (printable record)))
               open)
        indent (apply str (repeat (count prefix) " "))
        tagged? (or record (= :entry (:type node)))
        pad (str indent (if (or tagged? (= :set (:type node))) "  " " "))
        children (with-context (ordered-children node) context)
        body (into [] (mapcat #(lines % pad opts)) children)
        [first-op first-text] (first body)
        ;; Share a delimiter with context, but never mark the enclosing
        ;; collection as added or removed just because an edge child is.
        opening (str prefix open)
        body (if (and (not tagged?) (= first-op :same))
               (assoc body 0 [:same (str opening (subs first-text (count pad)))])
               (into [[:same opening]] body))]
    (if (= :same (first (peek body)))
      (update-in body [(dec (count body)) 1] str close)
      (conj body [:same (str indent close)]))))

(defn- lines [{:keys [op value] :as node} pad {:keys [width color?] :as opts}]
  (let [prefix (if (contains? node :key) (str pad (key-prefix (:key node))) pad)]
    (case op
      :gap [[:same (str pad "… " (:size node) " unchanged")]]
      :same [[:same (str prefix (preview value (- width (count prefix))))]]
      (:add :del) (value-lines op prefix value width)
      :replace (let [{:keys [old new]} node
                     ;; A whole replacement can hide a nested entry/vector
                     ;; transition because pr-str prints both as vectors.
                     width (if (and (= (map-entry? old) (map-entry? new))
                                    (= old new))
                             0 width)]
                 (concat (value-lines :del prefix old width)
                         (value-lines :add prefix new width)))
      :str [[:same (str prefix (inline-string (:segments node) color?))]]
      :coll (collection-lines node prefix opts))))

(defn render-script
  "Render the net changes made by script to a, with no trailing newline.
  :context is the number of unchanged siblings on either side of each
  change (default 2, nil for all). :width is a soft line width (default
  80). :color? enables ANSI colours (default false)."
  ([a script] (render-script a script nil))
  ([a script opts]
   (let [{:keys [width context color?] :as opts} (merge {:width 80 :context 2} opts)]
     (when-not (and (pos-int? width) (or (nil? context) (nat-int? context)))
       (throw (ex-info "Expected positive :width and non-negative or nil :context" opts)))
     ;; A lazy caller can realize this diff inside println. Inline string
     ;; segments rely on pr-str supplying quotes even in that context.
     (binding [*print-readably* true
               *print-meta* false
               *print-dup* false
               *print-namespace-maps* false
               *print-length* nil
               *print-level* nil
               #?@(:cljs [*print-fn-bodies* false])]
       (let [node (tree/annotate a script)]
         (if (= :same (:op node))
           "No changes."
           (str/join "\n"
                     (for [[op line] (lines node "" (assoc opts :width (- width 2)))]
                       (colour color? op (str (case op :del "- " :add "+ " "  ") line))))))))))

(defn render-diff
  "Diff a and b and return a human-readable string. Accepts render-script
  and editscript.core/diff options. Defaults to :algo :quick, :str-diff
  :none and :color? false."
  ([a b] (render-diff a b nil))
  ([a b opts]
   (render-script a (e/diff a b (merge {:algo :quick} opts)) opts)))

(defn print-script
  "Print render-script with a final newline. ANSI colour defaults to on."
  ([a script] (print-script a script nil))
  ([a script opts]
   (println (render-script a script (merge {:color? true} opts)))))

(defn print-diff
  "Print render-diff with a final newline. ANSI colour defaults to on."
  ([a b] (print-diff a b nil))
  ([a b opts]
   (println (render-diff a b (merge {:color? true} opts)))))
