# ADR 0024: aget reads typed arrays directly

Status: accepted (2026-12-11).

## Context

SCI registered `clojure.core/aget` with `copy-core-var`, so a call in a
script invoked the core fn. Its two-argument arity is:

    (clojure.lang.Reflector/prepRet (.getComponentType (class array))
                                    (. Array (get array idx)))

`java.lang.reflect.Array/get` checks the array type on every call and
boxes the element. Compiled Clojure does not run that arity. The compiler
uses the `:inline` of `aget`, `(. clojure.lang.RT (aget a (int i)))`, which
is a direct read when the array is hinted.

`aset` has had its own fn in SCI, `aset*`, since `3657f5ee`. It dispatches
on the component type and calls the typed `RT/aset` overload.

## Decision

On `:clj`, `clojure.core/aget` is `aget*` in `sci.impl.namespaces`.

With one index that is a Long or an Integer, `aget*` compares the class of
the array with the classes of the eight primitive array types and reads
with the matching hint. An array of a reference type is read as `objects`.
Doubles, ints, longs and object arrays are tested first.

A Long index goes through `RT/intCast`, which throws "integer overflow"
for a value outside the int range. The core fn throws the same. `.intValue`
or an unchecked cast would keep the low 32 bits, and
`(aget (long-array 2) 4294967296)` would return element 0.

A call with an index of another type, or with a value that is not an
array, goes to the core fn.

A call with two or more indices is `(apply aget* (aget* arr idx) idxs)`,
so each read goes through `aget*`.

ClojureDart and CLJS keep `copy-core-var`.

## Behavior

Results are the same as with the core fn. One message changes. An index
past the end threw `ArrayIndexOutOfBoundsException` with no message. It
now has the message of the JVM bounds check,
`Index 5 out of bounds for length 2`. Native sci and native bb give the
same message.

## Measurements

JVM, Clojure 1.12, a loop of 1M `(+ acc (aget a (rem i 1000)))`, one JVM
per workload and side, min of 3 interleaved rounds, in ms:

| Array | master | branch |
|---|---|---|
| double | 64.1 | 15.4 |
| int | 62.1 | 14.4 |
| Object | 55.2 | 15.0 |
| float | 63.6 | 19.2 |

Direct linking gives the same times.

Two indices. JVM, a loop of 1M reads from an array of 100 double arrays,
in ms:

| Form | master | branch |
|---|---|---|
| `(aget a i j)` | 2059 | 58.0 |
| `(aget (aget a i) j)` | 110.7 | 27.7 |

On master the variadic arity of the core fn calls `aget` on an unhinted
value, which reflects on every read. On the branch the `apply` and the
rest seq remain, so `(aget a i j)` takes about twice the time of the nested
form.

A first version handled only double, int, long and Object arrays and sent
the rest to the core fn through a var. The float loop took 74.2 ms without
direct linking, slower than master. All eight types are handled now.

Native bb, GraalVM 25.0.4, against sci `2f62bc5c`, one build per side, 3
runs each, in ms:

| Workload | master | branch |
|---|---|---|
| double array, 1M | 34.8 to 34.9 | 31.6 to 31.8 |
| int array, 1M | 39.7 to 40.3 | 37.7 to 37.9 |
| Object array, 1M | 34.7 to 35.0 | 32.4 |
| float array, 1M | 40.7 to 41.3 | 39.5 to 40.0 |
| helitorus draw, 900 rings | 2.72 to 2.76 | 2.47 to 2.51 |
| inc loop, 3M | 29.6 to 29.9 | 29.7 to 30.0 |

The image has 74,611 compilation units and 75,648,176 bytes on both sides.

The gain in the native image is 5% to 10%. The 4x is a JVM result.

## Not done

- A fixed two-index arity, which would drop the `apply`.
- `aset*` dispatches on the component type with `condp identical?`.
  `aget*` compares array classes. The two were not made alike.
- The native numbers come from one build per side.
