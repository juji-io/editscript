# One changed value beside a shared vector

[Workload](src/editscript/bench/shared_values.cljc) for
[#39](https://github.com/juji-io/editscript/issues/39).
The input is a map with a vector of distinct maps at `:a` and a message at
`[:b :message]`. Only the message changes. Both versions refer to the exact
same vector. The harness checks identity before timing and verifies each
patch after timing. Each cell is median diff time in milliseconds over
seven runs after three warmups, with `:vec-timeout nil`.

Apple M3 Pro, OpenJDK 21.0.13, Clojure 1.12.5, Node 24.21.0,
ClojureScript 1.12.145 with simple optimizations. The baseline is
0.8.0 (`0692e0e`). The new measurements use the 1.0 development tree.

| Runtime | Rows | A* 0.8 | A* 1.0 | Quick 0.8 | Quick 1.0 |
| --- | ---: | ---: | ---: | ---: | ---: |
| JVM | 1,000 | 1.249 | 0.089 | 0.009 | 0.010 |
| JVM | 10,000 | 8.801 | 0.147 | 0.017 | 0.022 |
| JVM | 100,000 | 47.764 | 0.075 | 0.008 | 0.008 |
| JVM | 1,000,000 | 987.462 | 0.071 | 0.007 | 0.009 |
| Node | 1,000 | 1.365 | 0.154 | 0.071 | 0.055 |
| Node | 10,000 | 19.753 | 0.082 | 0.021 | 0.025 |
| Node | 100,000 | 222.226 | 0.082 | 0.047 | 0.026 |
| Node | 1,000,000 | 2794.995 | 0.088 | 0.034 | 0.023 |

For an unsorted root map of at least two bindings,
A* checks whether the key set is unchanged and just one value differs by
identity. It can then index only that pair of values. Replacing that child
already costs less than replacing the whole map. With a positive
`:max-depth`, A* counts the root key against the depth limit before
indexing the changed value. The check scales with the
number of root bindings. Other input shapes can still require a metadata
walk over shared values. Quick skips identical branches as it encounters
them and remains useful when many branches change. Sub-millisecond timings
are noisy. These results describe this workload only.

Run from the project root with the Leiningen development dependencies.
To compare another revision, put its source directory first on the
classpath while keeping this benchmark on the classpath.

```sh
CP="bench/src:$(lein classpath)"
java -Xmx1800m -cp "$CP" clojure.main -m editscript.bench.shared-values
java -Xmx1300m -cp "$CP" clojure.main -m cljs.main \
  -co '{:target :nodejs :output-dir "out/shared/js" :output-to "out/shared/bench.js" :optimizations :simple :cache-analysis false}' \
  -c editscript.bench.shared-values
node --max-old-space-size=2048 out/shared/bench.js
```
