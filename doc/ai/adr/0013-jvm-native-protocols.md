# ADR 0013: Bringing native protocol support to the JVM side

Status: half 1 implemented, see "Implementation of half 1". Half 2 is analysis
only. Follows ADR 0011/0012 (CLJS).

## Question

Can sci deftypes participate in host dispatch on the JVM the way they now do
on CLJS (ADR 0011): host code calling `get`/`assoc`/`datafy`/protocol fns on
sci instances dispatching into interpreted impls? Many "protocols" on the
JVM are clojure.lang interfaces, which are closed classes. What can be faked
and at what cost?

## Half 1: real Clojure protocols - fakeable, no bytecode

This section is the first sketch. The bridge and the payoff it describes were
not built. "Implementation of half 1" below describes the code.

JVM protocol fns dispatch via an interface fast path and then a runtime
registry keyed by CLASS (`find-protocol-impl`, populated by
`clojure.core/extend` - plain data, GraalVM-safe). The registry is the JVM
analog of the open JS object.

Obstacle: all sci deftypes share the `SciType` class, so per-sci-type
registration is impossible. Fix: transpose the CLJS design.

- `sci.lang.Type` data gets a per-type method table
  (`:sci.impl/jvm-impls`), the analog of `:sci.impl/js-prototype`.
- On first implementation of protocol P by any sci type, install ONE
  class-level bridge: `(extend SciType P {:m (fn [this & args] ...)})`.
  The bridge looks up `(-get-type this)` -> Type table -> sci impl, and
  throws missing-protocol on a miss. Idempotent (one bridge per
  protocol+class).
- `extend-type` is retroactive for free (the bridge reads the table live).
  reify routes through `getMethods`; records through `SciRecord` + the same
  bridge.

Easier than CLJS in one way: JVM protocols are runtime maps with `:sigs`
and `:on-interface` - detection and method info need no analyzer, no macro,
no munging, and there is no `:advanced` renaming story. `copy-var`
detection can be plain runtime code.

Known wart with no clean fix: host-side `satisfies?` over-reports. The
registry is class-keyed, so once any sci type extends P,
`(clojure.core/satisfies? P other-sci-instance)` is true from host code
even when that type did not implement it. Sci's own `satisfies?` can
consult the Type table (like `:satisfies-fn` on CLJS), but host code sees
class granularity. The CLJS marker-property trick has no JVM analog.
Document as a caveat.

Payoff: host `datafy`/`nav` (Datafiable/Navigable), `reduce` via
CollReduce, IKVReduce, and arbitrary library protocols work on sci
instances. Effort estimate: on the order of the CLJS reify+defrecord
rounds combined; reuses the concepts, none of the code.

### Implementation of half 1

The code is in `sci.impl.host-protocols`. It differs from the sketch above:

- The host protocol is not extended, so there is no bridge. With a bridge on
  `SciRecord`, `SciType` and `ICustomType`, `clojure.core/satisfies?` returns
  true in host code for every sci instance. That broke host code that chooses
  a branch with `satisfies?`, such as `indexing-reader?` of tools.reader in
  babashka and `transfer-editor!` in kmet.
- A copied method is a fn. For a sci instance whose type implements the
  protocol it calls the implementation in the Type table. For every other
  object it derefs the host method var and calls that, so host extensions made
  after the copy apply.
- Host code reaches sci implementations through the value of the copied method
  var and tests an object with `sci.core/satisfies?`. A host method called
  directly on a sci instance throws, as before the copy, unless the protocol
  sets `:extend-via-metadata`.
- If the protocol sets `:extend-via-metadata`, the method fn of Clojure looks
  in `(meta x)` before it dispatches on the class. The metadata of a sci
  instance therefore holds an entry for each method of such a protocol that
  its type implements, keyed by the qualified method symbol. Host code,
  including wrappers, aliases and libraries copied with `copy-ns`, then calls
  the methods directly. `clojure.core/satisfies?` returns false for these
  instances, as for every metadata implementation in Clojure.
- The value of an entry is one fn per method var, shared by all types. It
  calls the implementation of the type or `reify` of its first argument. For
  another object it calls the implementation of the class or throws. An entry
  copied to another object with `(with-meta y (meta x))` therefore never runs
  the implementation of `x`, and it uses the current implementation after a
  later `extend-type`. An earlier version stored the implementation fn of the
  type itself, which ran on the wrong object after such a copy.
- A type that leaves out a method still gets an entry for it, so the call
  throws and does not reach a host implementation on `Object`.
- A record merges the entries in when its metadata is read and removes them
  again in `with-meta`. The merged map of a type is computed when the type
  implements or extends a protocol, so reading the metadata of a record
  without metadata of its own allocates nothing. A `deftype` instance
  implements `IMeta` only.
- A `reify` gets the entries at construction. For host code it is a metadata
  implementation, so the Clojure rules for those apply: `with-meta` replaces
  the entries and a direct host call then throws or calls the new entry.
  `vary-meta` keeps them. The value of the copied method var calls the body
  in both cases. A Clojure `reify` keeps its implementation after `with-meta`.
- Scripts and host tools see these entries in `(meta x)`. An example is
  `rewrite-clj.node/coerce`, which returns a metadata node for such an
  instance.
- A `deftype` with map interfaces in babashka reads its metadata from its own
  `meta` method, so a direct host call on it throws. The value of the copied
  method var works.
- An implementation in the body of a type or `reify` goes first, then one in
  the metadata of the object if the protocol sets `:extend-via-metadata`, then
  one added with `extend`. Clojure uses the same order.
- Without `:extend-via-metadata`, a host fn that calls the method itself, such
  as `(defn wrapper [x] (area x))` or `(def alias-area area)`, throws for a sci
  instance after it is copied.
  This applies to every such fn in a library copied with `copy-ns`. A var with
  `:protocol` metadata that is not a method var of that protocol is copied as
  a plain value.
- Host classes, `Object` and `nil` are refused as extend targets in SCI.
  Babashka therefore keeps its multimethods for `Datafiable` and `Navigable`,
  because scripts extend those to host classes. To replace them, a copied
  protocol needs extensions to host classes that are stored in the context.
- In `deftype` and `defrecord`, a method of a copied protocol can be listed under
  another copied protocol, but not under `Object` or a SCI protocol. A method of
  a SCI protocol cannot be listed under a copied protocol. Clojure accepts a
  method under any protocol or interface of the type. SCI protocols have the
  same limit for methods listed under `Object`.
- A type created through `:deftype-fn` does not support `extend-type`. For a
  copied protocol, `extends?` returns true, but `satisfies?` returns false and
  method calls throw. SCI protocols fail there too.
- In `reify`, two copied protocols with the same method name and arity throw
  "Can't have 2 overloads with same arity". SCI protocols do the same.
- The `copy-var` macro of `sci.impl.copy-vars` detects a protocol, not the one
  of `sci.core`. Babashka exposes the `sci.core` macros to scripts, so a call to
  `resolve` there makes the Clojure compiler reachable in the native image and
  adds 30 MB.

## Half 2: clojure.lang interfaces - only via build-time class provisioning

`get`/`assoc`/`count`/`seq` dispatch on ILookup/Associative/Counted/Seqable
INTERFACES. Classes are closed; babashka's native image closes class
definition at build time. Options, ranked:

1. Curated stub tier + the same Type table. Generate at bb build
   (from config) a small lattice of stub classes: map-like
   (IPersistentMap pulls in ILookup/Associative/Counted/Seqable/IObj),
   seq-like, fn-like, deref-like. Stub methods delegate through the
   per-Type table, so extend-type is retroactive and the machinery is
   shared with half 1. This upgrades bb's existing `:deftype-fn`
   pre-compiled-combo approach from fixed methods to a live table.
   Interface inheritance keeps the combo count in the tens, not 2^N.
2. GraalVM dynamic proxies. `java.lang.reflect.Proxy` works in native
   image for interface combos registered at build; the InvocationHandler
   routes to the Type table. Same enumeration limit, but a new combo is a
   JSON config line instead of a handwritten class. Reflective-call
   overhead is noise under interpretation.
3. Plain-JVM embedders (non-native): full generality via runtime classgen
   (insn/ASM) behind the existing `:reify-fn`/`:deftype-fn` hooks,
   possibly as an optional sci-contrib artifact so sci core stays
   dependency-free.

Rejected: a mega-stub implementing every interface (lies to `instance?`,
breaks host code that branches on it - same reasoning as the CLJS
base-type rejection in ADR 0011) and running an embedded JVM (Espresso) to
regain `defineClass`.

## Suggested order if implemented

Half 1 first: self-contained and symmetric with #639. It is done for library
protocols. Then extensions of a copied protocol to host classes, which
`Datafiable` and `Navigable` in babashka need. Then the bb stub-tier upgrade
as a separate babashka-side project sharing the Type table.
