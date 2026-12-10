# ADR 0023: Long and Double fast paths in arithmetic call nodes

Status: Long path accepted (2026-12-05). Double path accepted (2026-12-10),
after a rejection on 2026-12-05. Computed arguments accepted (2026-12-10).
Integer path open.

## Context

A specialized arithmetic node calls `Numbers/add` and friends with two
`Object` arguments. That overload finds the types at run time and dispatches
through `Ops` three times:

    ops(x).combine(ops(y)).add((Number) x, (Number) y)

C2 inlines the chain on the JVM. Native image compiles it ahead of time
without a type profile, so `ops`, `combine`, `opsWith`, `Ops.add` and two
`Number.longValue` calls stay real calls. A `sample` profile of a symbolized
bb showed each of them as a separate frame.

## The Long path

A table entry marked `^:long` emits a guarded node body:

    (let [v0 <arg0> v1 <arg1>]
      (if (and (instance? Long v0) (instance? Long v1))
        (Numbers/add (.longValue ^Long v0) (.longValue ^Long v1))
        (Numbers/add v0 v1)))

Marked: `inc dec unchecked-inc unchecked-dec zero? pos? neg? + - *
unchecked-add unchecked-subtract unchecked-multiply < > <= >= == =`.

`rem` is unmarked. `Numbers.remainder(long, long)` throws "/ by zero" and the
boxed overload throws "Divide by zero".

The marks are on the `:clj` table only. The CLJS and ClojureDart tables are
unchanged.

Native bb, GraalVM 25.0.4, against sci `2793699e`, min of 3 interleaved
rounds, 3 builds per side:

| Workload | master | branch |
|---|---|---|
| fib 27 | 22.2 ms | 14.2 ms |
| collatz to 100k | 449 ms | 352 ms |
| inc/dec loop, 10M | 186 ms | 112 ms |
| multimethod calls, 300k | 41.1 ms | 37.2 ms |
| char scan, 2.7M | 272 ms | 268 ms |
| control without arithmetic nodes | 6.7 ms | 6.8 ms |

Code area 32.17 to 32.18 MB, same number of compilation units, same file
size. Not measured on the JVM.

## The Double path

An entry marked `^:double` gets a second guard after the Long one:

    (if (and (instance? Long v0) (instance? Long v1))
      (Numbers/add (.longValue ^Long v0) (.longValue ^Long v1))
      (if (and (instance? Double v0) (instance? Double v1))
        (Numbers/add (.doubleValue ^Double v0) (.doubleValue ^Double v1))
        (Numbers/add v0 v1)))

Marked: every `^:long` entry except `=`. `Util.equiv` returns true for the
same boxed NaN object and `(== NaN NaN)` on primitives is false.

The rejection of 2026-12-05 rested on an estimate of 10 KB of code area for
0.3% of the calls in bb's library tests. The measured cost is one
compilation unit. The code area stays at 32.19 MB and the file size is the
same to the byte on all three builds.

The workload that reopened it is `examples/helitorus.clj` in babashka/ffi,
which computes 10,800 vertices per frame in double math. A `sample` profile
of its compute loop showed about half of the samples in `Numbers.ops`,
`DoubleOps.combine`, `DoubleOps.opsWith`, `DoubleOps.multiply`,
`DoubleOps.add` and `Double.doubleValue`.

Native bb, GraalVM 25.0.4, against sci `6d2d6619`, min of 3 interleaved
rounds, 3 builds per side. Each cell is the range over the builds, in ms:

| Workload | master | branch |
|---|---|---|
| helitorus compute, 900 rings | 10.42 to 10.53 | 7.98 to 8.11 |
| helitorus draw, raylib stubbed | 3.39 to 3.41 | 3.08 to 3.10 |
| `(+ x 1.5)` loop, 3M | 60.1 to 61.3 | 43.3 to 43.7 |
| `(< x 3000000.0)` loop, 3M | 68.5 to 69.6 | 36.0 to 36.3 |
| `(* x 1.0000001)` and `(- y x)` loop, 3M | 91.9 to 94.1 | 55.0 to 55.5 |
| `(+ acc (* i 0.5))` loop, long with double, 1M | 30.0 to 30.2 | 30.1 to 30.9 |
| ratio `+` loop, 300k | 49.6 to 49.9 | 49.6 to 49.8 |
| fib 27 | 14.3 to 14.5 | 14.1 to 14.5 |
| collatz to 30k | 93.6 to 94.4 | 94.3 to 95.0 |
| inc loop, 3M | 29.5 to 30.2 | 29.3 to 29.6 |
| assoc and str loop, 200k | 17.5 to 17.8 | 17.3 to 17.8 |

The windowed example at 900 rings went from 60 to 67 fps, compute 10.9 to
8.4 ms per frame.

## Computed arguments

Before this change the static calls and both guards applied to calls whose
arguments are locals or constants. A call with a computed argument, such as
`(+ (* a b) c)`, evaluated its arguments and invoked the core fn.

`gen-return-call` now emits one fn per arity, `spec-call-1` and
`spec-call-2`, on `:clj` only. Each is a `case` over the specialized fns of
that arity with the same static call and guards as the other node shapes.
`spec-codes-1` and `spec-codes-2` map a core fn to its case code. Analysis
looks the code up once, and the node evaluates its arguments and calls the
switch fn with the code.

An earlier branch, `specialize-computed-args`, generated one node class per
specialized fn for this shape. It cost 115 compilation units and 99 KB of
file size and was not merged. The switch costs 12 compilation units. The
code area goes from 32.19 to 32.20 MB and the file grows by 16,528 bytes,
the same on all three builds. On single builds the switch was 3% to 9%
slower than the per-fn classes.

The same switch for the two older node shapes made the image 50 KB smaller
than master and the plain `inc` loop 20% slower, 29.8 to 36.0 ms. Those
shapes keep their per-fn nodes.

Native bb, GraalVM 25.0.4, against sci `8da0599b`, min of 3 interleaved
rounds, 3 builds per side. Each cell is the range over the builds, in ms:

| Workload | master | branch |
|---|---|---|
| helitorus compute, 900 rings | 8.08 to 8.22 | 6.48 to 6.54 |
| helitorus draw, raylib stubbed | 3.11 to 3.14 | 2.72 to 2.75 |
| `(+ (* x 0.999) (* y 0.001))` loop, doubles, 1M | 45.9 to 46.7 | 34.3 to 35.8 |
| `(+ (* i 2) (- acc i))` loop, longs, 1M | 25.6 to 25.8 | 21.0 to 21.2 |
| `(+ acc (* i 0.5))` loop, long with double, 1M | 30.2 to 30.9 | 25.4 to 25.5 |
| `(reduce (fn [a x] (+ a (* x 2))) 0 (range 1000000))` | 18.6 | 13.7 to 14.0 |
| fib 27 | 14.5 to 15.0 | 12.9 to 13.2 |
| collatz to 30k | 95.6 to 96.9 | 92.0 to 92.3 |
| `(+ acc (count v) (get m :a))` loop, 1M | 55.0 to 56.5 | 55.2 to 56.5 |
| `(+ x 1.5)` loop, 3M | 44.0 to 44.2 | 43.8 to 44.0 |
| `(< x 3000000.0)` loop, 3M | 35.7 to 36.0 | 35.7 to 36.4 |
| `(* x 1.0000001)` and `(- y x)` loop, 3M | 55.3 to 56.5 | 56.3 to 57.2 |
| inc loop, 3M | 29.7 to 30.0 | 29.9 to 30.9 |
| assoc and str loop, 200k | 17.0 to 18.2 | 18.1 to 18.2 |
| ratio `+` loop, 300k | 50.4 to 50.7 | 50.2 to 50.4 |

The `count` and `get` row has its computed arguments in a three-argument
`+` and is flat. The six rows after it contain no specialized call with a
computed argument and are controls.

## Which argument types occur

A scratch sci counted the argument classes at every marked call, with the
`specialize-computed-args` branch underneath so that calls with computed
arguments count too. Run: bb's full `script/run_lib_tests` on the JVM, 293
test namespaces, 0 failures.

27.3M calls, `=` excluded:

| Argument types | Share |
|---|---|
| Long, Long | 77.5% |
| an Integer on either side | 11.4% |
| Long with Double | 6.8% |
| BigInt, Ratio, BigDecimal and other numbers | 4.0% |
| Double, Double | 0.3% |

Per op where it differs:

| Op | Calls | Long | Integer | Long+Double | Double |
|---|---|---|---|---|---|
| `<` | 11.0M | 83.9% | 12.9% | 0.0% | 0.0% |
| `-` | 5.2M | 82.8% | 9.5% | 0.2% | 0.7% |
| `+` | 3.5M | 67.7% | 0.1% | 21.0% | 0.3% |
| `inc` | 1.9M | 80.3% | 19.1% | 0.0% | 0.5% |
| `*` | 1.5M | 22.9% | 1.0% | 74.2% | 2.0% |
| `<=` | 0.38M | 10.4% | 88.9% | 0.1% | 0.0% |
| `>` | 0.22M | 16.1% | 83.7% | 0.0% | 0.0% |
| `>=` | 0.14M | 6.6% | 93.2% | 0.0% | 0.0% |

`=`: 7.9M calls, 57.4% with a non-number, 22.1% with an Integer, 20.2%
Long/Long, 0.1% Double.

Source scan with edamame over 5,250 non-test files of 130 libraries in
`~/.gitlibs`, 21,930 arithmetic forms:

| Literal argument | Share |
|---|---|
| none | 68.4% |
| long | 21.7% |
| double | 9.9% |

`raylib-bb-ffi` holds 1,783 of the 2,174 forms with a double literal. 49 of
188 libraries have one. In the median library the count is 0.

## Decisions

Double/Double: accepted on 2026-12-10, see "The Double path". Rejected on
2026-12-05 on an estimate of 10 KB of code area for 0.3% of calls.

Computed arguments: accepted on 2026-12-10 as a switch fn per arity, see
"Computed arguments".

Long with Double: not now. 1.1M of the 1.9M mixed calls are `*`, which points
at a few hot loops in the test suites. Mixed `=` must stay generic in any
case: `(= 1 1.0)` is false, and the only `Util.equiv` overload that accepts a
long with a double is the boxed one.

Integer: open, and the next candidate. `count`, `.length`, `.size` and
`(int x)` return an Integer. The boxed path treats Integer as a long, so
widening with `.longValue` gives the same result.

## Limits of the counts

- The counts are executions, so hot loops dominate.
- Library test suites are not user scripts.
- Libraries marked `:isolated` ran in their own process on master sci and
  were not counted.
- `/`, `quot`, `rem`, `max` and `min` are not in the specialization table and
  were not counted.
