# Recursive set edits (#13)

The [JVM prototype](src/editscript/bench/set_matching.clj) tries all
one-to-one assignments for one to three removed and added compound
members in an unsorted root set. Each possible pair uses A* to diff the
members. Each path includes the complete member as it exists immediately
before that edit. The experiment rejects intermediate collisions, tied
minimum costs and scripts that fail to improve both UTF-8 EDN size and
`get-size`. It checks replay before accepting a candidate. All other cases
retain the ordinary A* result.

For example, changing one age can produce
`[[[{:id 1 :age 31} :age] :r 32]]`. If the same member changes twice,
the second path has to include the updated member again.

| Case | A* bytes | Prototype bytes | A* µs | Prototype µs |
| --- | ---: | ---: | ---: | ---: |
| Singleton set | 66 | 33 | 55.8 | 120.2 |
| One changed field | 66 | 33 | 88.1 | 129.0 |
| Two fields in one member | 66 | 66 | 70.8 | 115.2 |
| Intermediate collision | 66 | 66 | 82.5 | 128.8 |
| Tied assignments | 107 | 107 | 58.9 | 128.2 |
| Three changed members | 196 | 97 | 54.1 | 179.4 |
| Four changed members | 261 | 261 | 55.6 | 60.1 |

Apple M3 Pro, OpenJDK 21.0.13, Clojure 1.12.5. Each time is the median
per call across seven batches of 30 after three warmup batches. All cases
except the singleton include 20 unchanged integers. Prototype timing
includes computing the ordinary script, printing EDN to compare sizes
and verifying accepted candidates.

Matching halved the stored size for isolated field edits in these examples.
It also added work on every case, including the cases with no savings.
Keep the experiment outside the library until a cheaper cost estimate
and measurements on representative sets justify enabling it.

```sh
java -cp "bench/src:$(lein classpath)" clojure.main -m editscript.bench.set-matching
```
