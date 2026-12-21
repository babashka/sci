# ADR 0026: fold constant last argument in `or`

Status: open (2026-12-21).

## Context

ADR 0017 added constant-condition folding to `return-if`: when the analyzed
condition is a `ConstantNode` (or any non-Eval value on the JVM), the branch
is resolved at analysis time and the runtime node disappears. `return-and` and
`return-or` in `analyzer.cljc` have no equivalent folding.

A corpus scan of 20,525 Clojure source files across `~/dev` and `~/.gitlibs`
(bb script using edamame, 7,293 parse errors excluded) counted:

| form | total | last arg is constant | share |
|---|---|---|---|
| `(and ...)` | 7,926 | 10 (falsey const) | 0.1% |
| `(or ...)` | 6,793 | 1,022 (truthy const) | 15.0% |

The `and` case is negligible. The `or` case is common.

## The pattern

The 15% share of `or` forms with a truthy constant last arg comes from the
standard default-value idiom:

```clojure
(or m :default)
(or (:key opts) "fallback")
(or x 0)
(or pred true)
```

In SCI, `(or expr :kw)` currently produces a node that:

1. Evaluates `expr` via `t/eval`.
2. If falsey, evaluates a `ConstantNode` via a second `t/eval`.

The second `t/eval` call is on a known constant. It can be replaced with the
constant value itself, removing the protocol dispatch (and on the native image,
the devirtualized call overhead).

## Proposed change

In `return-or`, after `analyze-children-tail`, inspect the last analyzed child
with `const-node?` (already defined in `analyzer.cljc`). When it is a constant:

- Extract its value with `const-node-val`.
- Replace the final `(t/eval last-child ctx bindings)` in every arity branch
  with the value directly (a literal or a captured local at closure-creation
  time).

The arity-unrolled case (1–5 children) needs the check once per arity. The
recursive >5 case recurses with the same children, so the fold applies there
too on the last leaf.

The `and` case with a falsey constant last arg is structurally symmetric but
fires on only 0.1% of forms; it is not worth the code complexity.

## `const-node?` and `const-node-val`

Both helpers are already defined at the top of `analyzer.cljc` (added in ADR
0017) and are platform-correct for `:clj`, `:cljs`, and `:cljd`. No new
infrastructure is needed.

## Expected benefit

- Removes one `t/eval` protocol call per `(or expr const)` evaluation when
  `expr` is falsey — which is the common case for default-value patterns such
  as `(or (:timeout opts) 5000)` where the key is often absent.
- Removes the node entirely when the constant is the only child: `(or :kw)`
  → ConstantNode at analysis time (already handled by the arity-1 path which
  returns `(analyze ctx (nth children 0))`; a constant child becomes a
  ConstantNode directly).
- Native image benefit mirrors ADR 0017: GraalVM does not profile-specialize
  interface calls, so removing the call is a real win, not just a hidden
  devirtualization.

## What to measure

Micro: a loop of `(or x :default)` where `x` is alternately nil and non-nil.
Real code: a hot loop over a map with optional keys, e.g.
`(or (:timeout opts) 5000)` repeated 1M times with `opts` = `{}`.

Control workloads with no constant last arg should be unchanged.

## Relationship to ADR 0017

ADR 0017 found that the `cond` `:else` clause expands to `(if :else expr nil)`,
and that the constant-condition fold eliminated the wrapper node on the JVM for
the first time (it had silently not fired before due to a `ConstantNode` vs
`constant?` mismatch). Check whether `(or expr :kw)` similarly expands through
any macro path before reaching `return-or`, or whether it is handled directly.
In SCI `and`/`or` are first-class special forms dispatched in `dispatch-special`,
not macros — so `return-or` sees them directly.

## Notes

- The `and` fold (last falsey const) was checked and fires on 0.1% of forms.
  Do not implement it unless a measurement shows a real workload benefit.
- The fold should not change behavior: `(or (side-effect) :kw)` still
  evaluates `(side-effect)` before short-circuiting to `:kw`.
- `(or)` with no args returns `nil` and is unaffected (arity 0 is a constant
  `nil` already).
