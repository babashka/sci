# ADR 0023: Long fast path in arithmetic call nodes, no Double path

Status: Long path proposed on branch `long-fast-path`. Double path rejected.
Integer path open. (2026-12-05)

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

Double/Double: rejected. The estimate is 10 KB of code area, the same as the
Long path, for 0.3% of calls.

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
