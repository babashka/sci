# ADR 0025: a var call derefs the var directly

Status: accepted (2026-12-16).

## Context

A call such as `(f x)`, where `f` resolves to a `sci.lang.Var`, ran
`((IFn) var).invoke(x)`. `Var.invoke` is `(@this x)`: it derefs the var and
makes a second `IFn` call on the value. In a native image there is no
run-time profile, so GraalVM rarely inlines these interface calls.

## Decision

On `:clj`, `gen-return-call` in `analyzer.cljc` emits a second node for 1
and 2 arguments. The analyzer picks it if the callee is a `sci.lang.Var`.
The node evaluates the arguments into locals, then calls
`(.deref ^sci.lang.Var f)` and invokes the result.

The node keeps the var, never its root. `deref` reads a thread binding
before the root. Redefinition, `with-redefs`, `binding` and a change of
`:dynamic` metadata after analysis behave as before.

The var is dereferenced after the arguments are evaluated, the same order as
`Var.invoke` for every other arity. A test pins this for 1, 2 and 3
arguments. JVM Clojure and SCI on CLJS deref first, so an argument that
redefines the var calls the old value there and the new value here.

## Measurements

Native bb on an Apple M4 Max, GraalVM 25.0.4. Two builds of master
`db093808` and two of the branch, interleaved over 5 rounds. A workload
counts as faster only if both branch builds beat both master builds.

| workload | time saved |
|---|---|
| fib 25 | 8.1% |
| `first` and `next` over a list | 6.6% |
| scoring maps with a `defn` | 5.6% |
| string trim and filter | 4.3% |
| `identity` in a loop | 4.2% |
| user fn, 1 argument | 4.0% |
| user fn, 2 arguments | 3.6% |
| HoneySQL, 100 formats | 1.1% |

A 0-argument fn, `assoc`, a dynamic var under `binding` and a loop without
calls stayed within the difference between the two master builds, which was
up to 4.6%.

The code area grows by 30 compilation units, from 32.23 to 32.24 MB.

## Rejected

- 0 arguments: no gain beyond build noise.
- 3 or more arguments: the first prototype gave inconsistent results at 3,
  and each arity adds a node.
- Skipping dynamic vars: `deref` handles the binding, so the check only kept
  them on the slower node.
- Deref before the arguments: calls with 3 or more arguments would still
  deref after them, which gives two orders on the JVM.
- CLJS: a similar change for fn frames gained nothing in node. V8 likely
  inlines the extra call already. Not measured for var calls.
- CLJD: not measured.
