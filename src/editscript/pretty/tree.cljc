;;
;; Copyright (c) Huahai Yang. All rights reserved.
;; The use and distribution terms for this software are covered by the
;; Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;; which can be found in the file LICENSE at the root of this distribution.
;; By using this software in any fashion, you are agreeing to be bound by
;; the terms of this license.
;; You must not remove this notice, or any other, from this software.
;;

(ns ^:no-doc editscript.pretty.tree
  (:require [clojure.string :as str]
            [editscript.edit :as e]
            [editscript.patch :as patch]
            [editscript.util.common :as common]))

(defn- same [value] {:op :same :value value})

(defn- same-value?
  "Compare actual keys and members, including in whole-value replacements.
  A sorted collection's comparator may ignore changes to their fields."
  [a b]
  (or (identical? a b)
      (and (= a b)
           (case (e/get-type a)
             :map (every? (fn [[k v]]
                            (when-let [[k' v'] (find b k)]
                              (and (same-value? k k') (same-value? v v'))))
                          a)
             :set (every? #(same-value? % (get b % (e/nada))) a)
             (:vec :lst :entry) (and (= (map-entry? a) (map-entry? b))
                                     (every? true? (map same-value? a b)))
             true))))

(defn- project
  [node old?]
  (let [{:keys [op type children segments value]} node
        omit (if old? :add :del)]
    (case op
      :replace (if old? (:old node) (:new node))
      :str (str/join (keep (fn [[kind s]] (when-not (= kind omit) s)) segments))
      :coll (let [items (for [child children :when (not= omit (:op child))]
                          (let [v (project child old?)]
                            (if (= :map type) [(:key child) v] v)))]
              (case type
                :entry (apply e/make-entry items)
                :vec (vec items)
                :lst (into '() (reverse items))
                :map (into (or (:record-base node) (:sorted-base node) {}) items)
                :set (into (or (:sorted-base node) #{}) items)))
      value)))

(defn before [tree] (project tree true))
(defn after [tree] (project tree false))

(defn- code-unit [s i]
  #?(:cljs (.charCodeAt s i)
     :default (int (nth s i))))

(defn- safe-segment? [[_ s]]
  (or (empty? s)
      (and (not (<= 0xDC00 (code-unit s 0) 0xDFFF))
           (not (<= 0xD800 (code-unit s (dec (count s))) 0xDBFF)))))

(defn- string-segments
  "Consume the original units exactly as patch does. Attach delimiters to
  the following token, keeping separate positions for the two sides."
  [s op ops]
  (let [level (case op :s :character :sw :word :sl :line)
        source (common/transform-str s level)
        sep (case op :s "" :sw " " :sl "\n")
        slice (if (= op :s) subs subvec)
        join (fn [units] (if (= op :s) units (str/join sep (flatten units))))]
    (loop [i 0, emitted? false, edits (seq ops), out []]
      (if-let [edit (first edits)]
        (let [[kind arg] (if (integer? edit) [:same edit] edit)
              end (+ i (case kind :+ 0 :r (count arg) arg))]
          ;; Patch can skip past the source without reading the skipped units.
          ;; In that case there is no source slice for an inline annotation.
          (when (<= end (count source))
            (let [copied? (and (= kind :same) (pos? arg))
                  added? (and (#{:+ :r} kind) (seq arg))
                  old-sep (if (pos? i) sep "")
                  new-sep (if emitted? sep "")
                  old (join (slice source i end))
                  out (cond
                        copied?
                        (if (= old-sep new-sep)
                          (conj out [:same (str old-sep old)])
                          (conj out (if emitted? [:add sep] [:del sep]) [:same old]))
                        (= kind :same) out
                        (and (= kind :r) (= old-sep new-sep))
                        (conj out [:same old-sep] [:del old] [:add (join arg)])
                        :else
                        (cond-> out
                          (< i end) (conj [:del (str old-sep old)])
                          added? (conj [:add (str new-sep (join arg))])))]
              (recur end (or emitted? copied? (boolean added?)) (next edits) out))))
        (filterv (comp seq second) out)))))

(defn- replacement
  [a edits]
  (let [b (patch/patch-edits a edits)
        [_ op ops] (first edits)
        whole {:op :replace :old a :new b}]
    (cond
      (identical? a (e/nada)) {:op :add :value b}
      (same-value? a b) (same a)
      (and (= 1 (count edits)) (#{:s :sw :sl} op))
      (let [node {:op :str :segments (string-segments a op ops)}]
        ;; Tokenization can lose delimiters and character edits can split
        ;; surrogate pairs. Only display segments faithful to both strings.
        (if (and (seq (:segments node))
                 (every? safe-segment? (:segments node))
                 (= a (before node)) (= b (after node)))
          node
          whole))
      :else whole)))

(declare annotate*)

(defn- child-edit [[path op value]]
  [(subvec path 1) op value])

(defn- map-entry-nodes [k old changes]
  (let [missing? (identical? old (e/nada))
        removed {:op :del :value old :key k}
        ;; Assoc preserves the stored key. After a dissoc the first write
        ;; establishes a new key, possibly equivalent under the comparator.
        final-key (reduce (fn [key [path op]]
                            (cond
                              (and (= 1 (count path)) (= :- op)) (e/nada)
                              (identical? (e/nada) key) (first path)
                              :else key))
                          (if missing? (e/nada) k) changes)]
    (cond
      (identical? final-key (e/nada)) (when-not missing? [removed])
      (not= k final-key)
      (let [v (patch/patch-edits old (mapv child-edit changes))]
        (conj (if missing? [] [removed]) {:op :add :value v :key final-key}))
      :else [(assoc (annotate* old (mapv child-edit changes)) :key k)])))

(defn- append-new-keys [children a by-key edits]
  ;; group-by loses insertion order once the map grows. Keep the original
  ;; groups for keys like ##NaN that cannot find themselves by lookup.
  (loop [ks (seq (remove #(contains? a %) (distinct (map ffirst edits))))
         unmatched (remove #(contains? by-key (key %)) by-key)
         out children]
    (if ks
      (let [entry (find by-key (first ks))
            [k changes] (or entry (first unmatched))]
        (recur (next ks) (if entry unmatched (next unmatched))
               (into out (map-entry-nodes k (e/nada) changes))))
      out)))

(defn- map-children [a edits]
  (let [by-key (if (sorted? a)
                 (reduce #(update %1 (ffirst %2) (fnil conj []) %2) (empty a) edits)
                 (group-by ffirst edits))
        ;; Only a sorted map needs new keys interleaved with existing ones.
        entries (if (sorted? a)
                  (into a (for [k (keys by-key) :when (not (contains? a k))]
                            [k (e/nada)]))
                  a)
        children (reduce (fn [out [k v]]
                           (if-let [changes (get by-key k)]
                             (into out (map-entry-nodes k v changes))
                             (conj out (assoc (same v) :key k))))
                         [] entries)]
    (if (sorted? a)
      children
      (append-new-keys children a by-key edits))))

;; A sequence cursor keeps processed slots on the left and pending ones on
;; the right. Deleted slots stay in display order but never count as live.
(defn- seek-slot [[left right pos] target]
  (cond
    (> pos target)
    (let [slot (peek left)]
      (recur [(pop left) (cons slot right) (if (:deleted? slot) pos (dec pos))]
             target))
    (:deleted? (first right))
    (recur [(conj left (first right)) (next right) pos] target)
    (and (< pos target) (seq right))
    (recur [(conj left (first right)) (next right) (inc pos)] target)
    :else [left right pos]))

(defn- edit-slot [type cursor [path op value :as edit]]
  (let [index (first path)
        direct? (= 1 (count path))
        ;; List operations use split-at, which clamps at either end.
        clamp? (and (= type :lst) direct? (#{:+ :- :r} op))
        [left right pos] (seek-slot cursor (max 0 index))
        slot (first right)]
    (cond
      (and (not clamp?) (not= index pos))
      (throw (ex-info "Sequence index out of bounds" {:edit edit}))

      ;; Vector assoc at count appends, even when the new value is nil.
      (and direct? (or (= :+ op) (and (= :r op) (nil? slot))))
      [(conj left {:value (e/nada) :edits [[[] :+ value]]}) right (inc pos)]

      (nil? slot)
      (if (and clamp? (= :- op))
        [left right pos]
        (throw (ex-info "Missing sequence element" {:edit edit})))

      (and direct? (= :- op))
      [(if (identical? (e/nada) (:value slot))
         left
         (conj left (assoc slot :deleted? true)))
       (next right) pos]

      :else
      [left (cons (update slot :edits (fnil conj []) (child-edit edit))
                  (next right)) pos])))

(defn- reconcile-run [run]
  ;; Match corresponding positions within a contiguous run only. Crossing
  ;; an existing child could hide a real move or change either projection.
  (let [removed (filterv #(= :del (:op %)) run)
        added (filterv #(= :add (:op %)) run)
        n (min (count removed) (count added))]
    (loop [i 0 start 0 result []]
      (if (= i n)
        (if (zero? start)
          run
          (into (into result (subvec removed start)) (subvec added start)))
        (let [old (:value (nth removed i))]
          (if (same-value? old (:value (nth added i)))
            (recur (inc i) (inc i)
                   (-> result
                       (into (subvec removed start i))
                       (into (subvec added start i))
                       (conj (same old))))
            (recur (inc i) start result)))))))

(defn- sequence-children [a edits]
  (let [[left right] (reduce (partial edit-slot (e/get-type a))
                             [[] (map #(hash-map :value %) a) 0] edits)
        children (mapv (fn [{:keys [value deleted? edits]}]
                         (if deleted?
                           {:op :del :value value}
                           (annotate* value edits)))
                       (concat left right))
        structural? #(contains? #{:add :del} (:op %))]
    (if (and (some #(= :del (:op %)) children)
             (some #(= :add (:op %)) children))
      (into [] (mapcat #(if (structural? (first %)) (reconcile-run %) %))
            (partition-by structural? children))
      children)))

(defn- edit-member
  "Track provenance only for changed members. A collision leaves the
  existing member in place and removes the one being edited."
  [[members origins] [path op value :as edit]]
  (let [direct? (= 1 (count path))
        k (get members (first path) (first path))]
    (cond
      (and direct? (= op :+))
      [(conj members value)
       (if (contains? members value) origins (assoc origins value [(e/nada) []]))]
      (and direct? (= op :-)) [(disj members k) (dissoc origins k)]
      :else
      (let [change (child-edit edit)
            v (patch/patch* (get members k) change)
            [source changes] (get origins k [k []])
            remaining (disj members k)
            origins (dissoc origins k)]
        [(conj remaining v)
         (if (contains? remaining v)
           origins
           (assoc origins v [source (conj changes change)]))]))))

(defn- stored-member? [members v]
  (same-value? v (get members v (e/nada))))

(defn- set-children [a edits]
  (let [[members origins] (reduce edit-member [a {}] edits)
        ;; A reintroduced original value is unchanged by membership.
        pairs (into {} (keep (fn [[v [source changes]]]
                               (when (and (not (identical? (e/nada) source))
                                          (stored-member? a source)
                                          (not (stored-member? members source))
                                          (not (stored-member? a v)))
                                 [source [v changes]])))
                    origins)
        paired (set (map first (vals pairs)))
        added (remove #(or (stored-member? a %) (contains? paired %)) members)
        ;; A sorted union alone would discard an addition that compares
        ;; equal to the removed member. Keep both at its original position.
        order (if (sorted? a)
                (let [additions (into (empty a) added)]
                  (mapcat (fn [k]
                            (if (and (contains? a k) (contains? additions k))
                              [k (get additions k)]
                              [k]))
                          (into a additions)))
                (concat a added))]
    (mapv (fn [k]
            (cond
              (not (stored-member? a k)) {:op :add :value k}
              (stored-member? members k) (same k)
              (contains? pairs k) (annotate* k (second (get pairs k)))
              :else {:op :del :value k}))
          order)))

(defn- record-base [a edits]
  ;; Records have no empty instance. Remove deleted keys before projecting
  ;; either side. Deleting a declared field also drops the record type.
  (reduce (fn [base [path op]]
            (if (and (= :- op) (= 1 (count path)))
              (dissoc base (first path))
              base))
          a edits))

(defn- annotate* [a edits]
  (cond
    (empty? edits) (same a)
    ;; A whole-value edit supersedes the detail of earlier changes.
    (some (comp empty? first) edits) (replacement a edits)
    :else
    (let [base (when (record? a) (record-base a edits))
          type (if base :map (e/get-type a))
          children (case type
                     :map (map-children a edits)
                     :set (set-children a edits)
                     :entry (let [slots (group-by ffirst edits)]
                              (mapv #(annotate* (nth a %) (mapv child-edit (get slots %)))
                                    [0 1]))
                     (:vec :lst) (sequence-children a edits))
          node (cond-> {:op :coll :type type :children children
                        :sorted-base (when (sorted? a) (empty a))}
                 base (assoc :record-base base))]
      (cond
        (and base (not (record? base))) {:op :replace :old a :new (after node)}
        (every? #(= :same (:op %)) children) (same a)
        (and (#{:vec :lst} type)
             (some #(= :del (:op %)) children)
             (same-value? a (after node))) (same a)
        :else node))))

(defn annotate
  "Return the net change, resolving each path in the state at that edit."
  [a script]
  (annotate* a (e/get-edits script)))
