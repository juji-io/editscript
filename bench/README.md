# Benchmarks

The patch benchmark compares the original one-edit-at-a-time implementation
with the batched implementation. Diff scripts are generated before timing, so
the results measure patching only.

Run every patch workload from this directory:

```bash
lein run -m patch-bench
```

Run one or more named workloads:

```bash
lein run -m patch-bench generated-large vector-prefix-delete
```

The available workloads are `single-nested-replace`, `generated-large`,
`vector-prefix-delete`, and `list-prefix-delete`. `generated-large` uses
reproducibly seeded `test.check` generators. Results are written to
`patch-time.csv`.

The existing cross-library diff benchmark remains in `bench.clj`.

## Equal values

Compare `=`, `same-data?` and an empty quick diff on two independently
built vectors of 200,000 pairs, map entries or maps. Each column reports
the median of eleven runs after seven warmups. Input construction is
outside the timed interval. Run from this directory with the JVM's
default JIT settings, since Leiningen can limit compilation to tier 1.

```bash
java -Xmx1400m -cp "$(lein classpath)" clojure.main -m equality-bench
```

## A* on map entries

Run `lein run -m entry-sequence-bench` from this directory to measure
default A* on `(vec m)` for a 2,000-entry hash map with 100 and 500
changed values. Each row reports the median of seven diff times after
three warmups and the corresponding edit count. Check that the script
retains one edit per changed value. A single root replacement can
indicate a timeout. Each sample verifies replay and native entry types
outside the timed interval.

## A* priority queue

The A* queue benchmark keeps the previous non-pruning queue as a local
baseline. It measures two drawing diffs and a deterministic reprioritization
workload, while also counting state expansions or queue entries visible to the
caller.

Run all workloads:

```bash
lein run -m a-star-queue-bench
```

Run selected workloads:

```bash
lein run -m a-star-queue-bench drawing-1-to-4 reprioritize-1000
```

Results are written to `a-star-queue-time.csv`.

## Pairing-heap two-pass merge

The advanced ClojureScript benchmark compares the former recursive two-pass
merge with the iterative implementation. A repeated 2,048-sibling workload
measures throughput, while a 100,000-sibling root records whether each variant
can complete without exhausting the JavaScript stack. Both variants are first
drained at a bounded size and checked for identical heap order.

```bash
lein cljsbuild once pairing-two-pass
node ../out/bench/pairing-two-pass.js pairing-two-pass-time.csv
```

## A* search pruning and memoization

The A* search benchmark records elapsed time alongside state expansions,
frontier-vector results, `Coord` and `Step` constructor calls, recursive cost
calls, unique node pairs, actual cost computations, memo hits, and final script
cost. It includes the drawing workload and nested workloads where replacement
competes with an overlapping search.

```bash
lein run -m a-star-search-bench
```

An optional first argument selects the output file, which is useful for
capturing results before and after a search change:

```bash
lein run -m a-star-search-bench a-star-search-baseline.csv
```

`a-star-frontier-baseline.csv` retains the allocation counts from the previous
`Step`-and-vector frontier for comparison.

## A* indexing

The indexing benchmark uses two 2,000-element vectors whose elements are a
structurally shared nested value. It measures indexing one input, indexing both
inputs with separate or shared metadata contexts, and the complete A* diff so
indexing changes can be compared with their end-to-end effect. The diff workload
is round-trip checked before timing. Results also record how many index nodes
were actually created out of the two input trees.

```bash
lein run -m index-bench index-time.csv
```

Additional arguments select individual workloads. For example:

```bash
lein run -m index-bench index-time.csv index-both-shared-2000
```

## Identity-based size caching

The identity-cache benchmark isolates metadata caching from lazy node
realization. It compares cached and uncached indexing and A* diffs over both a
repeated shared subtree and independently allocated, structurally equal trees.
It records cache lookups, hits, misses, and hit rate alongside elapsed time.

```bash
lein run -m index-cache-bench index-cache-time.csv
```

Individual cached or uncached workloads can be selected after the output file.

## Node counting and change ratio

The node-count benchmark compares the allocation-light size fold with the
previous lazy-index implementation. It covers shared and independently
allocated 2,000-element trees; the fold reuses the size of consecutive
identical children without allocating a global cache. The ratio workloads
contain 500 origin-subtree deletions and use a full identity cache, exercising
reuse of sizes collected while counting the origin.

```bash
lein run -m node-count-bench node-count-time.csv
```

Individual direct or index-backed controls can be selected after the output
file.

## Wu sequence frontier

The Wu benchmark compares the dense native-array frontier and compact
backpointer trace with the previous transient-map frontier. It covers sparse
edits, a dense replacement, one long matching snake, and a large length delta.
Every workload is checked for exact edit-vector equality before timing.

```bash
lein run -m wu-frontier-bench wu-frontier-time.csv
```

Individual `-arrays` or `-map` controls can be selected after the output file.

## EditScript construction

The edit-builder benchmark compares the public synchronized, auto-sized
`EditScript` mutation path with the internal single-owner transient builder.
It also measures the transient path with its lazy script size forced inside the
timed operation. It uses mixed batches of 1,000, 10,000, and 50,000 additions,
deletions, data replacements, and string replacements. Before timing, every
batch is checked for exact edit-vector, size, count, and edit-distance
equivalence.

```bash
lein run -m edit-builder-bench edit-builder-time.csv
```

Individual `-public`, `-transient`, or `-transient-sized` workloads can be
selected after the output file. Speedup is reported when the public control for
the same batch is also selected.

## Missing-value sentinel

The nada benchmark compares the singleton sentinel with the previous fresh
`reify` allocation on quick diffs between disjoint 1,000-, 10,000-, and
50,000-entry maps. Each workload produces two edits—and therefore two sentinel
lookups—per entry. It reports both Criterium elapsed time and JVM
thread-allocation bytes, and validates exact scripts and round trips before
timing.

```bash
lein run -m nada-bench nada-time.csv
```

Individual `-legacy-fresh` or `-singleton` workloads can be selected after the
output file. Comparative columns are populated when both variants are selected.

## Set difference traversal

The set benchmark compares direct set iteration plus `contains?` with the
previous pair of materialized `clojure.set/difference` results. It runs the real
quick-diff path over 50,000-element sets with 99%, 50%, and no overlap. Scripts,
sizes, and round trips are validated before Criterium time and JVM
thread-allocation measurements.

```bash
lein run -m set-diff-bench set-diff-time.csv
```

Individual `-legacy-difference` or `-contains` workloads can be selected after
the output file. Comparative columns require both variants for the workload.

## String patch assembly

The string-patch benchmark compares segment-aware native assembly with the
previous generic `flatten`/`join` or variadic `apply str` finalization.
Character, word, and line scripts contain 20,000–80,000 compact edit tokens.
Each pair is checked for exact output equality before Criterium time and JVM
thread-allocation measurements.

```bash
lein run -m string-patch-bench string-patch-time.csv
```

Individual `-legacy-flatten-apply` or `-segment-builder` workloads can be
selected after the output file. Comparative columns require both variants.

## ClojureScript A* missing-cost lookup

The A* lookup benchmark compares the previous boxed `goog.math.Long` sentinel
with native JavaScript positive infinity. Its advanced Node build measures five
million persistent-map lookups and cost comparisons with either all keys
present or half of the keys missing, and verifies identical branch checksums.

```bash
lein cljsbuild once a-star-g
node ../out/bench/a-star-g-lookup.js a-star-g-lookup-time.csv
```
