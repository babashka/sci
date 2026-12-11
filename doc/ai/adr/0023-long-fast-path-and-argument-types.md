# ADR 0023: Long and Double fast paths in arithmetic call nodes

Status: Long path accepted (2026-12-05). Double path accepted (2026-12-10),
after a rejection on 2026-12-05. Computed arguments accepted (2026-12-10).
Three or more arguments accepted (2026-12-11). Integer path open.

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

`gen-return-call` now emits two maps on `:clj`, `spec-arg-fns-1` and
`spec-arg-fns-2`. Each maps a specialized core fn to a fn of that arity
with the same static call and guards as the other node shapes. For a call
with a computed argument, analysis replaces the core fn with the fn from the
map. The node is the generic one.

Two other designs were built and measured:

- `specialize-computed-args` generated one node class per specialized fn
  for this shape. It cost 115 compilation units and 99 KB of file size.
- One switch fn per arity, a `case` over the specialized fns, called from a
  new node with a code. It cost 12 compilation units and 16,528 bytes. On
  the JVM the `(+ (* i 2) (- acc i))` loop went from 4.2 to 7.1 ms when
  sci is compiled without direct linking, because the node calls the
  switch fn through its var. With the switch fn in a local hinted
  `IFn$LOOO` the loop took 4.9 ms.

The fns in a map cost 42 compilation units. The code area goes from 32.19
to 32.20 MB and the file grows by 16,576 bytes, the same on all three
builds.

The switch for the two older node shapes made the image 50 KB smaller than
master and the plain `inc` loop 20% slower, 29.8 to 36.0 ms. Those shapes
keep their per-fn nodes.

Native bb, GraalVM 25.0.4, against sci `8da0599b`, min of 3 interleaved
rounds, 3 builds per side. Each cell is the range over the builds, in ms:

| Workload | master | branch |
|---|---|---|
| helitorus compute, 900 rings | 7.80 to 7.95 | 6.49 to 6.52 |
| helitorus draw, raylib stubbed | 3.03 to 3.04 | 2.70 to 2.71 |
| `(+ (* x 0.999) (* y 0.001))` loop, doubles, 1M | 44.5 to 45.5 | 34.4 to 35.0 |
| `(+ (* i 2) (- acc i))` loop, longs, 1M | 25.0 to 25.2 | 20.9 to 21.0 |
| `(+ acc (* i 0.5))` loop, long with double, 1M | 29.6 to 30.4 | 25.2 to 25.5 |
| `(reduce (fn [a x] (+ a (* x 2))) 0 (range 1000000))` | 18.0 to 18.1 | 13.8 to 14.2 |
| `(+ acc (first s))` seq walk, 1M | 31.1 to 31.5 | 26.5 to 27.2 |
| `(+ acc (mm x))` multimethod loop, 500k | 21.5 to 21.9 | 18.4 to 19.1 |
| fib 27 | 14.2 to 14.3 | 12.6 to 12.8 |
| collatz to 30k | 93.5 to 94.8 | 91.1 to 92.4 |
| `(+ acc (count v) (get m :a))` loop, 1M | 53.1 to 55.8 | 53.6 to 55.6 |
| `(+ x 1.5)` loop, 3M | 42.8 to 43.0 | 42.6 to 43.1 |
| `(< x 3000000.0)` loop, 3M | 35.3 to 35.4 | 35.2 to 35.4 |
| `(* x 1.0000001)` and `(- y x)` loop, 3M | 53.8 to 54.0 | 54.2 to 55.6 |
| inc loop, 3M | 29.1 to 29.2 | 29.2 |
| assoc and str loop, 200k | 16.9 to 17.7 | 16.4 to 17.6 |
| ratio `+` loop, 300k | 49.1 to 49.4 | 48.4 to 49.2 |

The `count` and `get` row has its computed arguments in a three-argument
`+` and is flat. The six rows after it contain no specialized call with a
computed argument and are controls.

JVM, Clojure 1.12, one JVM per workload and side, min of 3 interleaved
rounds, in ms. The gain is in the native image only:

| Workload | master | branch | master, direct linking | branch, direct linking |
|---|---|---|---|---|
| `(+ (* i 2) (- acc i))` loop, longs, 1M | 4.2 | 4.2 | 4.2 | 4.2 |
| `(+ (* x 0.999) (* y 0.001))` loop, doubles, 1M | 10.9 | 10.9 | 11.0 | 10.8 |
| fib 25 | 3.4 | 3.1 | 3.2 | 2.9 |
| inc loop, 3M | 4.8 | 4.6 | 4.6 | 4.8 |

bb's `script/run_lib_tests` passes on a native bb built from the branch.

## Three or more arguments

Before this change `(+ a b c)` evaluated its arguments and invoked the core
fn, which takes the variadic arity and reduces over a seq.

On `:clj` the analyzer now builds a call of `+`, `-`, `*`, `/`, `max` or
`min` with 3 to 16 arguments as nested two-argument calls, `(+ (+ a b) c)`.
The `:inline` of these vars in Clojure does the same. The arguments are
analyzed once. `return-nary-call` then calls `return-call` for the first
two children and once more for each further child, with the node so far as
the first argument. The inner node is a computed argument of the outer one,
so both go through the specialized paths. All nodes share the stack frame
of the call, and error locations are the same as before.

A first version rewrote the form to `(+ (+ a b) c)` and analyzed it again.
That resolved the head symbol once per argument and made analysis of these
calls 1.6x to 4x slower, see the analysis table below. `(- a)` is in the one-argument table
with `Numbers/minus`.

`(+ a b)` now runs before `c` is evaluated. Before, all arguments were
evaluated first. The order is the one of compiled Clojure.

`apply`, `map` and other uses of the fn as a value are unchanged.

A call with 17 or more arguments keeps the variadic core fn. Each folded
argument adds a level of nesting in the nodes at run time. With the first
version, which also recursed in `analyze`, `(+ x x ...)` overflowed the
stack at about 675 arguments. The depth that the current version reaches
was not measured. 16 stays as the limit.

`+'`, `-'` and `*'` are not folded.

Table entries for two-argument `/`, `max` and `min` were built and left
out. They gained 5% on a `(/ x 3.0)` loop and 3% on a `max` and `min` loop
and cost 33 compilation units.

Cost: 8 compilation units. The code area goes from 32.20 to 32.21 MB and
the file grows by 16 bytes, the same on all three builds.

Native bb, GraalVM 25.0.4, against sci `f013d481`, min of 3 interleaved
rounds, 3 builds per side. Each cell is the range over the builds, in ms:

| Workload | master | branch |
|---|---|---|
| `(+ acc i 1 2)` loop, 1M | 54.9 to 55.1 | 22.6 to 22.8 |
| `(+ (* x 0.5 0.9) 1.0 0.25)` loop, 1M | 69.3 to 71.4 | 28.9 to 29.4 |
| `(+ acc (count v) (get m :a))` loop, 1M | 53.6 to 55.1 | 40.6 to 41.4 |
| helitorus compute, 900 rings | 6.49 to 6.53 | 5.65 to 5.67 |
| `(- x)` loop, 1M | 15.4 to 15.7 | 12.4 to 12.6 |
| `(/ x 3.0)` loop, 1M | 26.9 to 27.4 | 27.0 to 27.6 |
| `(max (min i 500000) x)` loop, 1M | 30.3 to 31.1 | 30.4 to 30.9 |
| fib 27 | 12.5 to 12.9 | 12.5 to 12.8 |
| inc loop, 3M | 29.1 to 29.5 | 29.0 to 30.6 |
| assoc and str loop, 200k | 16.4 to 17.5 | 17.2 to 17.7 |

JVM, Clojure 1.12, one JVM per workload and side, min of 3 interleaved
rounds, in ms:

| Workload | master | branch | master, direct linking | branch, direct linking |
|---|---|---|---|---|
| `(+ acc i 1 2)` loop, 1M | 22.8 | 9.6 | 23.3 | 9.6 |
| `(+ (* x 0.5 0.9) 1.0 0.25)` loop, 1M | 37.8 | 18.9 | 36.4 | 17.9 |
| `(- x)` loop, 1M | 2.7 | 2.7 | 2.7 | 2.6 |
| `(+ (* i 2) (- acc i))` loop, 1M | 4.2 | 4.2 | 4.0 | 4.1 |
| inc loop, 3M | 4.6 | 4.7 | 4.9 | 4.6 |

Both tables were measured on the first version, before the limit of 16
arguments. A check of the current version on one native build and on the
JVM gave the same times for the first three rows.

Analysis time. JVM, Clojure 1.12, parse and analysis of a fn form with 200
copies of the calls, body not run, one JVM per workload and side, min of 3
interleaved rounds, in ms:

| Calls in the body | master | first version | branch |
|---|---|---|---|
| `(+ a b)`, `(* a b)`, `(- b c)`, `(< a c)` | 0.82 | 0.83 | 0.83 |
| `+`, `*`, `-`, `max` with 3 arguments | 0.97 | 1.56 | 1.00 |
| `+`, `*`, `-`, `min` with 4 arguments | 1.09 | 2.28 | 1.17 |
| `+` and `*` with 16 arguments | 1.34 | 5.28 | 1.36 |
| `get`, `=`, `inc`, `nth`, `count`, `nil?`, `first`, `assoc` | 1.62 | 1.67 | 1.66 |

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

Computed arguments: accepted on 2026-12-10 as one fn per specialized fn and
arity, see "Computed arguments".

Three or more arguments: accepted on 2026-12-11 as a rewrite to nested
two-argument calls, see "Three or more arguments".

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
