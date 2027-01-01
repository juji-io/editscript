<p align="center"><img src="logo.png" alt="editscript logo" height="140"></img></p>
<h1 align="center">Editscript</h1>
<p align="center">🔦  Diff and patch for Clojure/Clojurescript data. 🧩	</p>

<p align="center">
<a href="https://cljdoc.org/d/juji/editscript"><img src="https://cljdoc.org/badge/juji/editscript" alt="editscript on cljdoc"></img></a>
<a href="https://badge.fury.io/js/clj-editscript"><img src="https://badge.fury.io/js/clj-editscript.svg" alt="npm"></img></a>
<a href="https://clojars.org/juji/editscript"><img src="https://img.shields.io/clojars/v/juji/editscript.svg?color=sucess" alt="clojars"></img></a>
<a href="https://github.com/juji-io/editscript/actions"><img src="https://github.com/juji-io/editscript/actions/workflows/build.yml/badge.svg?branch=master" alt="editscript build status"></img></a>
</p>

## :hear_no_evil: What is it?

Editscript computes a sequence of edits between two Clojure or ClojureScript
values. Applying those edits to the first value reconstructs the second under
Clojure equality (`=`). It traverses regular maps, vectors, lists, sets and
map entries, and treats other values as leaves. Equal values can share the
original representation. For example, an equal list and vector need no edits.
Metadata changes alone produce no edits.

## :satisfied: Status

This library is stable and has been in production use to power the core product
of [Juji](https://juji.io) for several years now. If you are also using
Editscript, please drop a line at issue
[#17](https://github.com/juji-io/editscript/issues/17) so we may make a list of
users here:

* [clerk](https://github.com/nextjournal/clerk) uses Editscript to improves
  usability of synchronised atom by sending a minimal diff from the JVM to the
  browser, achieving 60fps sync for updates from the browser to the JVM and
  back.
* [Evident Systems](https://www.evidentsystems.com/) uses Editscript as the main
  way of evaluating changes within the convergent reference type in their CRDT
  library, [Converge](https://github.com/evidentsystems/converge).
* [microdata.no](https://microdata.no) uses Editscript to sync client state to
  server so users can pick up their work where they left it.
* [Oche](https://oche.com) uses Editscript to sync game state between client and server.
* [Streetlinx](https://streetlinx.com) uses Editscript to capture deltas to
  drive a newsfeed and generate alerts.

## :tada: Usage

See my [Clojure/north 2020 Talk](https://youtu.be/n-avEZHEHg8): Data Diffing
Based Software Architecture Patterns.

```Clojure
(require '[editscript.core :as e])

;; Here are two pieces of data, a and b
(def a ["Hello word" 24 22 {:a [1 2 3]} 1 3 #{1 2}])
(def b ["Hello world" 24 23 {:a [2 3]} 1 3 #{1 2 3}])

;; compute the editscript between a and b using the default options
(def d (e/diff a b))

;; look at the editscript
(e/get-edits d)
;;==>
;; [[[0] :r "Hello world"] [[2] :r 23] [[3 :a 0] :-] [[6 3] :+ 3]]

;; diff using the quick algorithm and diff the strings by character
;; there are other string diff levels: :word, :line, or :none (default)
(def d-q (e/diff a b {:algo :quick :str-diff :character}))

(e/get-edits d-q)
;;=>
;; [[[0] :s [9 [:+ "l"] 1]] [[2] :r 23] [[3 :a 0] :-] [[6 3] :+ 3]]

;; get the edit distance, i.e. number of edits
(e/edit-distance d)
;;==> 4

;; get the size of the editscript, i.e. number of nodes
(e/get-size d)
;;==> 23

;; patch a with the editscript to get back b, so that
(= b (e/patch a d))
;;==> true
(= b (e/patch a d-q))
;;==> true

```

### Paths and operations

Each edit uses a path relative to the state **after all earlier edits**.
An empty path `[]` names the root. Maps use keys, sets use the member itself,
and vectors and lists use zero-based indices. A standalone map entry has two
fixed positions, key at `0` and value at `1`. Editing either preserves the
native entry type.
An entry and a two-element vector or list can compare equal. Switching
between them still emits a replacement so subsequent edits in a combined
script can insert or delete sequence elements.
Changing a record's type also requires a replacement, even when all
its fields are unchanged.

```clojure
(e/locate {:user {:age 31}} [:user :age])           ;; => 31
(e/locate {:active false} [:active] :missing)       ;; => false
(e/locate [nil] [1] :missing)                       ;; => :missing
(e/locate #{nil} [nil] :missing)                    ;; => nil

(def before (find {:user {:age 31}} :user))
(def after  (find {:user {:age 32}} :user))
(e/get-edits (e/diff before after {:algo :quick}))  ;; => [[[1 :age] :r 32]]
(map-entry? (e/patch before (e/diff before after))) ;; => true
```

`locate` returns the input for `[]`. Missing keys or members, keys that
cannot be compared in a sorted collection, invalid or out-of-range
indices and paths descending through a scalar return `nil` by default.
Pass a distinct third argument to distinguish a missing path from a stored
`nil`.

| Edit | Effect |
| --- | --- |
| `[path :+ value]` | Add a binding or member, or insert at a sequence index. |
| `[path :-]` | Remove the value at the path. |
| `[path :r value]` | Replace the value, including an entire subtree. |
| `[path :s edits]` | Edit a string by character. |
| `[path :sw edits]` | Edit a string by space-separated words. |
| `[path :sl edits]` | Edit a string by line. |

Inside string edits, an integer copies that many source units, `[:- n]`
skips `n` units, `[:+ segment]` inserts a segment and `[:r segment]`
replaces as many units as the segment contains. A segment is a string for
`:s` and a vector of strings for `:sw` or `:sl`. Word and line edits rejoin
units with a space or LF. If that would change the target, for example by
dropping a final newline, `diff` replaces the whole string.

A single edit can cover many changed keys. For example, both scripts below
patch `{}` to `{:foo :bar}`, and only the second path mentions `:foo`.

```clojure
(e/get-edits (e/diff {} {:foo :bar} {:algo :a-star :vec-timeout nil}))
;; => [[[] :r {:foo :bar}]]
(e/get-edits (e/diff {} {:foo :bar} {:algo :quick :vec-timeout nil}))
;; => [[[:foo] :+ :bar]]
```

### Saving and combining scripts

Save the vector from `get-edits` alongside its original input or a reference
to that version. Restore it with `edits->script`. The edit format supports
replay across releases even when a newer algorithm chooses different edits.
Use a serializer that preserves the types you need. For instance, plain EDN
reads a printed map entry in a replacement payload as a vector.

```clojure
(def start [1 [2 3] 4])
(def step1 (e/diff start [[2 3] 4] {:algo :quick}))
(def step2 (e/diff [[2 3] 4] [4] {:algo :quick}))
(def saved (e/get-edits (e/combine step1 step2)))
;; => [[[0] :-] [[0] :-]]
(e/patch start (e/edits->script saved)) ;; => [4]

;; Inspect each deletion before applying it.
(reduce (fn [state [path op :as edit]]
          (when (= op :-) (prn (e/locate state path)))
          (e/patch state (e/edits->script [edit])))
        start saved)
;; prints 1 and then [2 3], returns [4]
```

`combine` concatenates operations in order. The second script must start
from the first script's result. `change-ratio` counts added and replacement
nodes, one node per string edit and the nodes actually removed by each
deletion. It divides the total by the original node count (4/6 above).
Deleting an absent key or member contributes zero. Repeated changes can
produce a ratio greater than one.

### Diff options

* `:algo` defaults to `:a-star`, which searches for a compact script.
  Choose `:quick` for a fast traversal, especially when several large
  branches share structure. A* can skip indexing unchanged siblings when
  just one value in an ordinary root map differs by identity.
  See the [JVM and Node measurements](bench/shared-values.md).
* `:max-depth` defaults to `nil` (unlimited). A non-negative integer limits
  edit path length. At the limit a changed value is replaced as a whole.
  Zero permits only root edits. A* stops indexing at the limit and can
  still replace a shallower subtree.
* `:str-diff` accepts `:none` (default), `:character`, `:word` or `:line`.
  `:str-change-limit` defaults to `0.2`. String edits require more than
  80% of the original units to remain unchanged at this setting.
* `:vec-timeout` gives vector, list and string searches a shared deadline
  in milliseconds (default `1000`). A timed-out comparison falls back to
  replacement. Set it to `nil` to disable the deadline.

### Readable diffs

Use `editscript.pretty` to inspect a change at the REPL or render it to a
string for a log. The print functions use ANSI colour by default. The render
functions return plain text without a trailing newline.

```clojure
(require '[editscript.core :as e]
         '[editscript.pretty :as p])

(def old {:user {:name "Ann" :age 31 :role :reader :team :sales}})
(def new (assoc-in old [:user :age] 32))

(p/print-diff old new {:context 1})
```

```text
  {:user {
-         :age 31
+         :age 32
          :name "Ann"
          … 2 unchanged}}
```

To inspect a saved script, supply its original data so deleted and replaced
values are available. Script functions display the net changes from the
supplied operations, including whole-value replacements and combined scripts.
The renderer marks native map entries with `#entry` to distinguish them
from vectors. This marker appears only in the display. Saved edits keep
their original values.

```clojure
(def saved [[[:user :age] :r 32]])
(def script (e/edits->script saved))
(p/print-script old script {:color? false})
(p/render-script old script {:context 0})

(p/render-diff "hello word" "hello world" {:str-diff :character})
;; => "  \"hello wor{+l+}d\""
```

All four functions take an optional final options map.

* `:context` shows up to two unchanged siblings on each side of a change by
  default. Use `0` to hide them or `nil` to show them all. Large unchanged
  values are abbreviated.
* `:width` sets a soft line width (default `80`). Long scalars can exceed it.
* `:color?` turns ANSI colour on or off. Plain text keeps the `-` and `+`
  markers. Inline string edits use `[-deleted-]` and `{+inserted+}`.

`print-diff` and `render-diff` also take the usual `diff` options. They use
`:algo :quick` by default to show individual changes where A* might replace
a whole collection. Set `:algo :a-star` to use the normal `e/diff` default.
String edits are opt-in. If word or line edits lose a delimiter, the diff
functions fall back to whole-string replacements. A stored script can only
show the changes it actually makes.

## :green_book: Documentation

Please see [API Documentation](https://cljdoc.org/d/juji/editscript/CURRENT) for
more details.

## :shopping: Alternatives

Depending on your use cases, different libraries in this space may suit you
needs better. The `/bench` folder of this repo contains a benchmark comparing
the alternatives. The resulting charts of running [the benchmark](https://juji.io/blog/comparing-clojure-diff-libraries/) are included below:

![Diff time benchmark](bench/diff-time-bench.png)
![Diff size benchmark](bench/diff-size-bench.png)

[deep-diff2](https://github.com/lambdaisland/deep-diff2) applies Wu et al. 1990
[3] algorithm by first converting trees into linear structures. It is only
faster than A\* algorithm of Editscript. Its results are the largest in size.
Although unable to achieve optimal tree diffing with this approach, it has some
interesting uses, including visualization. It does not support patching.

[clojure.data/diff](https://clojuredocs.org/clojure.data/diff) and
[differ](https://github.com/Skinney/differ) are similar to the quick algorithm
of Editscript, in that they all do a naive walk-through of the data, so the
generated diff is not going to be optimal.

clojure.data/diff is good for detecting what part of the data have been changed
and how. But it is slow and the results are also large. It does not do patch
either.

differ looks very good by the numbers in the benchmark. It does patch, is fast
and the results the smallest (for it doesn't record editing operators).
Unfortunately, it cuts corners. It fails all the property based tests, even if
the tests considered only vectors and maps. Use it if you understand its failing
patterns and are able to avoid them in your data.

Editscript supports data preservation and recovery, and `editscript.pretty`
can display the same scripts for review.

## :zap: Diffing Algorithms

The default A\* algorithm minimizes a structural cost based on operations
and subtree sizes. Serialized byte counts also depend on the encoding and
the values in each path. Quick prioritizes speed. Both algorithms compare
sets by membership. A change inside a set member can appear as a deletion
and an addition, or A\* can replace the whole set.

### A\* diffing

This A\* algorithm aims to achieve optimal diffing in term of minimal size of
resulting editscript, useful for storage, query and restoration. This is an
original algorithm that has some unique properties: unlike many other general
tree differing algorithms such as Zhang & Shasha 1989 [4], our algorithm is
structure preserving.

Roughly speaking, the edit distance is defined on sub-trees rather than nodes,
such that the ancestor-descendant relationship and tree traversal order are
preserved, and nodes in the original tree does not split or merge. These
properties are useful for diffing and patching Clojure's immutable data
structures because we want to leverage structure sharing and use `identical?`
reference checks. The additional constraints also yield algorithms with better
run time performance than the general ones. Finally, these constraints feel
natural for a Clojure programmer.

The structure preserving properties were proposed in Lu 1979 [1] and Tanaka 1995
[2]. These papers describe diffing algorithms with O(|a||b|) time and space
complexity. We designed an A\* based algorithm to achieve some speedup. Instead
of searching the whole editing graph, we typically search a portion of it along
the diagonal.

A\* uses the quick sequence algorithm to align vectors and lists of leaves.
It also uses fast alignment when both sequences contain only map entries,
as in `(vec m)`. If each sequence has unique scalar keys, A\* aligns the
keys and compares the corresponding values. For repeated or collection
keys, it aligns whole entries. In both cases A\* can still emit nested edits
inside the paired entries.

Although much slower than the non-optimizing quick algorithm below, the
algorithm is practical for common Clojure data that include lots of maps. Maps
and sets do not incur the penalty of a large search space in the cases of
vectors and lists. For a [drawing data
set](https://github.com/justsml/json-diff-performance), the diffing time is less
than 3ms on a 2014 2.8 GHz Core i5 16GB MacBook Pro.

### Quick diffing

This quick diffing algorithm simply does an one pass comparison of two trees so
it is very fast. For sequence (vector and list) comparison, we implement Wu et
al. 1990, an algorithm with O(NP) time complexity, where P is the number of
deletions if `b` is longer than `a`.  The same sequence diffing algorithm is
also implemented in [diffit](https://github.com/friemen/diffit). Using their
benchmark, our implementation has slightly better performance due to more
optimizations. Keep in mind that our algorithm also handles nested Clojure data
structures. Compared  with our A\* algorithm, our quick algorithm can be up to
two orders of magnitude faster.

The Wu algorithm does not have replacement operations, and assumes each edit has
a unit cost. These do not work well for tree diffing. Consequently, the quick
algorithm does not produce optimal results in term of script size. In principle,
simply changing a pointer to point to `b` instead of `a` produces the fastest
"diffing" algorithm of the world, but that is not very useful. The quick
algorithm has a similar problem.

For instances, when consecutive deletions involving nested elements occur in a
sequence, the generated editscript can be large. For example:

```Clojure
(def a [2 {:a 42} 3 {:b 4} {:c 29}])
(def b [{:a 5} {:b 5}])

(diff a b {:algo :quick})
;;==>
;;[[[0] :-]
;; [[0] :-]
;; [[0] :-]
;; [[0 :b] :-]
;; [[0 :a] :+ 5]
;; [[1 :c] :-]
;; [[1 :b] :+ 5]]

(diff a b)
;;==>
;; [[[] :r [{:a 5} {:b 5}]]]

```
In this case, the quick algorithm seems to delete the original and then add
new ones back. The reason is that the quick algorithm does not drill down
(i.e. do replacement) at the correct places. It currently drills down wherever it
can. In this particular case, replacing the whole thing produces a smaller diff.
An optimizing algorithm is needed if minimal diffs are desired.

## :station: Platforms

This library supports JVM Clojure, Clojurescript, .NET Clojure and Babashka.

Clojurescript library has been tested with node, nashorn, chrome, safari,
firefox and lumo. E.g. run our test suite:

```bash
# Run Clojure tests
lein test

# Run Clojurescript tests on node.js
lein doo node

# Run Clojurescript tests on chrome
lein doo chrome browser once

```

## :bulb: Rationale

At Juji, we send changes of UI states back to server for persistence [see blog
post](https://juji.io/blog/this-is-how-we-revamped-the-ui-in-less-than-a-month/).
Such a use case requires a good diffing library for nested Clojure data
structures to avoid overwhelming our storage systems. I have not found such a
library in Clojure ecosystem, so I implemented my own. Hopefully this little
library could be of some use to further enhance the Clojure's unique strength of
[Data-Oriented
Programming](https://livebook.manning.com/#!/book/the-joy-of-clojure-second-edition/chapter-14/1).

Editscript is designed with stream processing in mind. An editscript should be
conceptualized as a chunk in a potentially endless stream of changes. Individual
editscripts can combine (concatenate) into a larger edistscript. I consider
editscript as a part of a larger data-oriented effort, that tries to elevate
the level of abstraction of data from the granularity of characters, bytes or
lines to that of maps, sets, vectors, and lists. So instead of talking about
change streams in bytes, we can talk about change streams in term of higher
level data structures.

## :roller_coaster: Roadmap

There are a few things I have some interest in exploring with this library. Of
course, ideas, suggestions and contributions are very welcome.

* Further speed up of the algorithms, e.g. better heuristic, hashing, and so on.
* Globally optimize an editscript stream.

## :green_book: References

[1] Lu, S. 1979, A Tree-to-tree distance and its application to cluster
analysis. IEEE Transactions on Pattern Analysis and Machine Intelligence. Vol.
PAMI-1 No.2. p219-224

[2] Tanaka, E., 1995, A note on a tree-to-tree editing problem. International
 Journal of Pattern Recognition and Artificial Intelligence. p167-172

[3] Wu, S. et al., 1990, An O(NP) Sequence Comparison Algorithm, Information
Processing Letters, 35:6, p317-23.

[4] Zhang, K. and Shasha, D. 1989, Simple fast algorithms for the editing
distance between trees and related problems. SIAM Journal of Computing,
18:1245–1262


## License

Copyright © 2018-2026 [Huahai Yang](https://huahaiy.github.io/) and
contributors.

Distributed under the Eclipse Public License either version 1.0 or (at
your option) any later version.
