# Changelog

For a list of breaking changes, check [here](#breaking-changes-1)

[SCI](https://github.com/babashka/sci): Configurable Clojure/Script interpreter suitable for scripting and Clojure DSLs

SCI is used in [babashka](https://github.com/babashka/babashka),
[nbb](https://github.com/babashka/nbb),
[clerk](https://github.com/nextjournal/clerk),
[joyride](https://github.com/BetterThanTomorrow/joyride/) and many
[other](https://github.com/babashka/sci#projects-using-sci) projects.

## Unreleased

### Enhancements / fixes

- Fix [#1092](https://github.com/babashka/sci/issues/1092): implement a host protocol copied with `copy-var`, `copy-var*` or `copy-ns` from SCI on the JVM. The host protocol stays unchanged. If it sets `:extend-via-metadata`, host code calls its methods on a SCI instance directly. Without that option, host code calls a method with the value of the copied method var. Based on an initial PR by [@yogthos](https://github.com/yogthos).
- Return the same result as Clojure from `satisfies?` on a copied host protocol on the JVM
- Add `sci.core/satisfies?` on the JVM: returns true if an object satisfies a host protocol, also if a SCI type or `reify` implements a copy of it
- Fix [scittle#151](https://github.com/babashka/scittle/issues/151): `or` and `and` return a quoted argument unevaluated in CLJS, such as `(or nil 'foo)`
- Speed up entering a `loop` on the JVM and ClojureDart, 2x to 2.5x in babashka, and 1.1x to 1.2x on a `doseq` over 3 elements
- Release the head of a lazy seq while a `loop` walks it on the JVM
- Speed up calls with only locals and constants as arguments on the JVM, such as `(< i n)`, 1.05x to 1.14x on loops of such calls in babashka
- Speed up analysis of `let`, 1.1x to 1.3x on loading a `let` form and about 4% on loading honey.sql in babashka
- Speed up calls to a var with 1 or 2 arguments on the JVM, such as `(f x)` with `f` a `defn`, 1.04x to 1.09x on loops of such calls in babashka
- Speed up map literals with up to 8 keyword keys and computed values on the JVM, such as `{:id (:id row) :n (inc x)}` (1.2x to 2.3x on loops that build such maps in babashka)
- Speed up calls to a fn with 1 to 3 arguments and no `&` rest argument on the JVM, such as `(reduce (fn [a b] (+ a b)) 0 xs)` (about 1.4x on that reduce in babashka)
- Speed up positional record construction, such as `(->Foo a b)` and `(Foo. a b)` (about 4.9x in babashka)
- Throw `ClassCastException` if a fn passed as a functional interface with a `boolean` method returns a non-boolean, e.g. `(.removeIf coll #{1 2})` ([CLJ-2997](https://clojure.atlassian.net/browse/CLJ-2997))
- Fall back to the runtime class for interop if the hinted class lacks the member, e.g. `(.getMessage ^Object e)`
- Allow `deftype`, `defrecord` and `reify` to implement `clojure.lang.IRef` on the JVM, for `add-watch`, `remove-watch`, `set-validator!` and `get-validator`
- Add `set-validator!` and `get-validator` on the JVM and in CLJS
- Throw `ClassCastException` when calling a `deftype` or `defrecord` without `IFn` on the JVM, instead of a `NullPointerException`
- Allow `(set! (.-x this) v)` on a mutable `deftype` field on the JVM
- Call the new value of a mutable `deftype` field after `set!`, such as `(set! f inc) (f 1)` in a method
- Allow `deftype` to implement `clojure.lang.IFn` on the JVM, such as `(deftype Foo [] clojure.lang.IFn (invoke [_ x] x))`
- Allow a type hint that names a host interface SCI implements as a protocol, such as `^clojure.lang.IDeref`
- Throw "Can only recur from tail position" for `recur` in a call argument or in function position, such as `(inc (recur 1))`
- Fix [#1146](https://github.com/babashka/sci/pull/1146): `recur` in a `reify`, `deftype` or `defrecord` method takes the parameters after `this`
- Fix [#1145](https://github.com/babashka/sci/issues/1145): `recur` in `lazy-seq` takes no args and reruns the body
- Throw "Can only recur from tail position" for `recur` in an `if` test, such as `(if (recur 1) 1 2)`
- Fix `lazy-seq` in a recurring `loop` or fn reading the locals of a later iteration
- Speed up map literals with non-constant keys or values (about 6x on the JVM)
- Speed up arithmetic and comparisons on longs in a GraalVM native image (about 1.5x on arithmetic loops in babashka)
- Speed up arithmetic and comparisons on doubles in a GraalVM native image (1.4x to 1.9x on arithmetic loops in babashka)
- Speed up core calls with computed arguments such as `(+ (* a b) c)` in a GraalVM native image (1.2x to 1.3x on arithmetic loops in babashka)
- Speed up `+`, `-`, `*`, `/`, `max` and `min` with 3 to 16 arguments on the JVM (about 2.4x on arithmetic loops in babashka)
- Speed up `-` with one argument in a GraalVM native image (about 1.2x)
- Speed up `/` with a double argument in a GraalVM native image (about 1.7x on a loop of divisions in babashka)
- Speed up `aget` on primitive and object arrays on the JVM (about 4x on a loop of `aget` calls)
- Speed up calls to a local fn with up to 4 arguments, such as `(f x)` with `f` a parameter (about 1.2x on a loop of such calls in babashka)
- Include the index and the array length in the message of an out-of-bounds `aget`
- Throw "Can't have 2 overloads with same arity" for a fn with two fixed arities of the same count
- Throw "Can't have fixed arity function with more params than variadic function" for `(fn ([a b] 1) ([a & r] 2))`
- Speed up map, vector and set literals with non-constant elements in CLJS (map and vector about 4x)
- Speed up `swap!` and `swap-vals!` with extra args (about 3.5x on the JVM)
- Fix `swap!` and `swap-vals!` with 3 or more extra args on a `deftype`, `defrecord` or `reify` of `IAtom` or `IAtom2`
- Fix [babashka#2306](https://github.com/babashka/babashka/issues/2306): a var defined after a reader tag, or inside `#?`, gets the line of its form
- Bump edamame to `1.6.45`

## 0.15.60

### Highlights

- [Sandboxing](https://github.com/babashka/sci/blob/master/CHANGELOG.md#sandboxing): `:deny` also applies to namespace introspection and aliasing. Document [why sandboxing on a JavaScript host is unsafe](https://github.com/babashka/sci#sandboxing-on-a-javascript-host-is-unsafe). See the [blog post](https://blog.michielborkent.nl/sci-sandboxing-js-host-unsafe.html)
- [Performance](https://github.com/babashka/sci/blob/master/CHANGELOG.md#performance): speed up evaluation (up to 25% on the JVM), `binding`, `try`, closures and fn calls, 0.6 MB off a babashka binary
- [Clojure 1.13](https://github.com/babashka/sci/blob/master/CHANGELOG.md#clojure-113): map destructuring with `:req!`, `:excess` and `:missing`, and the `selector` macro
- [Breaking](https://github.com/babashka/sci/blob/master/CHANGELOG.md#breaking): minimum Clojure version is `1.11.1`
- [Enhancements / fixes](https://github.com/babashka/sci/blob/master/CHANGELOG.md#enhancements--fixes) to protocols, macros, namespaces and the reader

### Breaking

- Minimum Clojure version is `1.11.1`
- `extend-type`, `extend-protocol` and `extend` on `clojure.lang/IDeref`, `IAtom`, `IAtom2` and `IFn` throw `is not a protocol` on the JVM

### Sandboxing

- [#1134](https://github.com/babashka/sci/pull/1134): `:deny` also applies to `ns-publics`, `ns-interns`, `ns-refers`, `ns-map`, `find-var`, `intern`, `alias`, `require :as` and `refer :rename`
- Document [why sandboxing on a JavaScript host is unsafe](README.md#sandboxing-on-a-javascript-host-is-unsafe)
- Without `:unrestricted`, adding a method to a built-in multimethod such as `clojure.lang/deref` or `inst-ms*` throws unless the dispatch value is a type, and `methods`, `prefers`, `prefer-method` and `remove-all-methods` on them throw
- A static method used as a value (`(let [f Integer/toHexString] ...)`) obeys `:static-methods` config, like a direct call: denied when unlisted on a closed class, overridden when an override is configured

### Performance

- Speed up evaluation (up to 25% on the JVM) and emit less code per node (0.6 MB off a babashka binary)
- Speed up calls to multi-arity fns (about 20% in a native image)
- Speed up calls to interpreted fns (about 8% in a native image)
- Speed up calls to a named `fn` that does not refer to its own name
- Speed up `let`, calls of local fns and creation of closures (about 4% on malli validators in native bb)
- Speed up closures that capture locals (up to 21% on the JVM, 24% on malli validators in native bb)
- Speed up `binding` (about 4x on the JVM, 2x in native bb) and `try` without a catch (about 4x)
- Speed up `try` with `catch` (about 4x in a native image)
- Speed up `try` with `finally` if `:interrupt-fn` is set (about 15% in a native image)
- Speed up analysis of `fn` params (up to 27% on the JVM)
- Speed up analysis of closures (about 7% on the JVM)
- Speed up analysis of `do` bodies (about 4% on the JVM)
- Allocate up to 15% less when analyzing symbols on the JVM
- `ns-map` is 6x faster and `ns-refers` 60x

### Clojure 1.13

- Clojure 1.13 map destructuring as of clojure/clojure 33fb064d (1.13.0-alpha11): `:req!`, `:excess` and `:missing` directives, `:defaults` removed. Adds the `selector` macro to `clojure.core`.
- A qualified key in `:ns/keys` keeps its own namespace: `{:foo/keys [bar/x]}` looks up `:bar/x`, not `:foo/x`
- `:ns/keys` qualifies unqualified keywords after `&`: `{:foo/keys! [a & :b]}` selects `:foo/b`
- `merge` returns the other argument unchanged if one argument is nil (Clojure 1.13)

### Enhancements / fixes

- Fix [#1135](https://github.com/babashka/sci/issues/1135): `ns-unmap` of a default `clojure.core` refer stops it from resolving
- Fix [#1136](https://github.com/babashka/sci/issues/1136): `ns-refers` and `ns-map` leave out vars excluded by `:refer-clojure`
- Fix `instance?` on a protocol returning `true` for a type the protocol is extended to, such as `nil` or `Object`, on the JVM
- `instance?` on a marker protocol implemented in a `deftype` body returns `true`, on the JVM
- `satisfies?` on a marker protocol implemented in a `deftype` body returns `true`
- `extends?` returns false for a type that does not implement the protocol
- `extend-type` of a record to `Inst` no longer makes a record with the same name in another context satisfy `Inst`
- `deftype`, `defrecord` and `reify` accept `clojure.lang.IBlockingDeref`
- `deftype` and `defrecord` methods for built-in interfaces such as `IDeref`, `IFn` and `Object` no longer stay in memory after their context is gone
- An excluded or unmapped `clojure.core` macro such as `fn` throws `Unable to resolve symbol` instead of `No matching clause`
- A macro var in call position expands, in analysis, `macroexpand-1` and `macroexpand`: `(eval (list #'when true 1))`
- Fix stack overflow in `clojure.walk/macroexpand-all` on a `reify` form
- `for`, `if-let`, `when-let`, `if-some`, `when-some`, `when-first` and `condp` name their internal locals with `__`, like Clojure's auto-gensyms
- `ns-aliases` keeps the alias of a removed namespace
- A var created by `intern` has the unqualified symbol, as in Clojure
- `import` is a macro that expands to `(do (clojure.core/import* "pkg.Class") ...)`
- Copy `:added` and `:deprecated` into the metadata of built-in vars
- `clojure.repl/print-doc` is a private var, so `ns-interns` of `clojure.repl` returns only vars
- `clojure.repl/doc` on `&`, `catch` and `finally` prints the docs of `fn` and `try`
- `read` at the end of a `LineNumberingPushbackReader` reads the underlying stream once
- Fix the location of a top-level symbol followed by a newline or the end of input when reading from a `LineNumberingPushbackReader`

## 0.15.59

- Fix [babashka#1874](https://github.com/babashka/babashka/issues/1874): `defmethod`, `prefer-method`, `remove-method` and `get-method` with a sci interface such as `clojure.lang.IDeref` dispatch on the class
- Fix interop with a `false` argument: `(Boolean. false)` picked the `String` overload
- Cache resolved JVM instance methods per call site for performance
- Fix [babashka#2030](https://github.com/babashka/babashka/issues/2030): `aset` on a primitive array was reflective and 170x slower than `aset-double`
- Bump edamame to `1.6.44`
- Fix [#1094](https://github.com/babashka/sci/issues/1094): a call to a multi-arity fn created a new fn for the called arity on every call, 25x slower than a single-arity call in CLJS
- Calling a multi-arity fn with fewer args than its variadic arity takes throws `Cannot call f with n arguments`
- CLJS: creating a closure inside a jitted fn is 4x to 9x faster, and creating a multi-arity fn compiles instead of escaping to the interpreter

## 0.15.58

- Support async functions by adding `:async true` in the attr map of `defn`.

## 0.15.57

- Clojure 1.13 map destructuring: `:keys!`, `:syms!`, `:strs!`, `&` inside a directive, `:select`, `:all` and `:defaults`. Adds `req!` and `some-vals` to `clojure.core`.
- More CLJS JIT performance improvements. Up to 20x on arithmetic-dense code for >2 arity. Keyword lookups, `instance?` and js globals no longer fall back to the interpreter.
- Expose `clojure.core/Inst` and `clojure.core/inst-ms*` on the JVM, so `defrecord`, `deftype`, `reify`, `extend-type` and `extend-protocol` can implement `inst-ms*` and have `inst-ms` and `inst?` pick it up. On CLJS `Inst` was already exposed as a native protocol.

## 0.15.56

Highlight:

### ClojureScript: JIT compilation.

SCI on CLJS compiles interpreted function bodies to JavaScript at runtime via `js/Function`. This is enabled by default and needs no configuration. When JIT is enabled, loops and numerical computations become much faster (and, in unrestricted contexts, JS interop too).

``` clojure
(require '[sci.core :as sci])

;; a tight numeric loop, evaluated by SCI (:advanced build)
(sci/eval-string "(time (loop [i 0 j 10000000] (if (zero? j) i (recur (inc i) (dec j)))))")
;; interpreter:  ~175 ms
;; JIT (default):  ~7 ms   — over 20x faster
```

When `eval` is unavailable (e.g. under a Content Security Policy) SCI falls back to the interpreter. Results, error messages and error locations should be identical. And of course, it works under `:advanced` compilation.

You can turn JIT off at runtime with `js/globalThis.SCI_DISABLE_JIT = true` before loading SCI, or in your Google Closure compile settings with `:closure-defines {sci.core/disable-jit true}`

- Errors thrown inside a `loop` now report a located stack frame for the `loop` form instead of a frame without location (all platforms, including babashka)
- New `:unrestricted` option on `init` and `eval-string`: when `true`, evaluated code may mutate built-in vars and CLJS instance interop skips `:classes` checks. The option applies only to the context it was passed to: a nested `eval-string` without it is sandboxed, also inside an unrestricted context. This replaces `enable-unrestricted-access!`.
- BREAKING: `enable-unrestricted-access!` now throws. Use the `:unrestricted` option instead. The old function set a process-global flag that leaked into nested contexts.
- BREAKING: the `sci.impl.unrestrict` namespace and its `*unrestricted*` dynamic var are removed. As with all `sci.impl` namespaces, do not rely on them: they are implementation detail.
- [#1063](https://github.com/babashka/sci/pull/1063): CLJS: `set!` on a deftype field accepts `^:unsynchronized-mutable` and `^:volatile-mutable`
- [#1063](https://github.com/babashka/sci/pull/1063): CLJS: `deftype` and `defrecord` fields are JS accessors on the type's prototype: `(.-field x)` works on instances, `(set! (.-field x) v)` mutates deftype fields
- Bump edamame to `1.6.42`
- Munging fixes around `(set! ...)`
- `set!` now returns value like CLJS

## 0.14.55

ClojureScript: native protocol support ([#639](https://github.com/babashka/sci/issues/639)). SCI code can implement CLJS protocols on `deftype`, `defrecord` and `reify`, and host code calling protocol methods on such instances dispatches into the sci implementations. Works under `:advanced` compilation.

- [#639](https://github.com/babashka/sci/issues/639): implement CLJS protocols like `ILookup` on `deftype`: host `get`, `assoc`, `count`, `satisfies?` etc. work on SCI instances
- Most `cljs.core` protocols are available in SCI now by default, including their method fns (`-lookup`, `-conj!`, ...).
- `IDeref`, `ISwap`, `IReset` and `IPrintWithWriter` implementations now also work from host code: `@`, `swap!`, `reset!` and `pr-str` on SCI instances
- `copy-var` on a protocol var and `copy-ns` protocol publics produce working protocol entries instead of inert copies

## 0.14.54

- ClojureDart support. See the [Flutter REPL example](examples/cljd-flutter-repl).
- Instance/static method+field overrides and `:closed` allowlist for `:classes`. See [docs](https://github.com/babashka/sci/blob/master/doc/interop-control.md).
- Improve performance for instance method interop: 1.6x on babashka.
- Fix self-require (a namespace requiring itself, e.g. via `:require-macros` for its own macros) being reported as a cyclic load dependency

## 0.13.53 (2026-06-20)

- **Security fix (sandbox escape):** a string type-hint (e.g. `^"some.Class" x`) bypassed the `:classes` allowlist. `resolve-type-hint` called `Class/forName` directly, loading and static-initializing any class on the classpath at analysis time, even when it was not in `:classes`. This affects you only if you use SCI to evaluate untrusted code and rely on `:classes` to sandbox it — upgrade to 0.13.53. Trusted-input usage (e.g. ordinary babashka scripts) is unaffected.
- `sci.interrupt` now provides `:interrupt-fn` aware `re-matches/re-find/re-seq` (JVM only)
- Fix [#1044](https://github.com/babashka/sci/issues/1044): add `sci.interrupt/interrupt!` to throw an interrupt that sandboxed `try`/`catch` cannot catch. See [docs](https://github.com/babashka/sci/blob/master/doc/interrupt.md).

## 0.13.52 (2025-06-16)

- Add `:interrupt-fn` option: a zero-arg function called on every interpreted fn entry. See [docs](https://github.com/babashka/sci/blob/master/doc/interrupt.md) ([@whilo](https://github.com/whilo))
- Fix `copy-var` incorrectly setting `:sci.impl/inlined` on functions whose unqualified name collides with a `clojure.core`/`cljs.core` inlined var (e.g. a third-party `get`), causing `with-redefs` to be bypassed [babashka#1979](https://github.com/babashka/babashka/issues/1979) ([@verberktstan](https://github.com/verberktstan))
- Fix CLJS regression where a `defrecord`/`deftype` type symbol referenced via a namespace alias (e.g. `(instance? r/Foo x)`) failed to resolve [nbb#410](https://github.com/babashka/nbb/issues/410)
- Fix `recur` with 20+ args in `loop` [#1035](https://github.com/babashka/sci/issues/1035)
- `if-let`, `if-some`, `when-let` and `when-some` now validate that the binding vector contains exactly two forms [#1037](https://github.com/babashka/sci/issues/1037) ([@vieirandre](https://github.com/vieirandre))
- `recur` now throws on mismatched argument count [#1034](https://github.com/babashka/sci/issues/1034) ([@vieirandre](https://github.com/vieirandre))
- `ancestors`, `descendants` and `parents` now normalize SCI types in hierarchy lookups [#1033](https://github.com/babashka/sci/issues/1033) ([@vieirandre](https://github.com/vieirandre))
- Support `IFn` on `defrecord`, `deftype` and `reify` [#808](https://github.com/babashka/sci/issues/808), [babashka#1386](https://github.com/babashka/babashka/issues/1386), [nbb#408](https://github.com/babashka/nbb/issues/408)
- Add test for `defrecord`/`deftype` in namespaces with special characters like `+` [babashka#1868](https://github.com/babashka/babashka/issues/1868)
- Fix `.sym` on user-defined vars returning qualified symbol instead of unqualified, matching Clojure
- `def` now replaces var metadata instead of merging, matching Clojure semantics. Previously, `(declare foo) (def foo 42)` would leave `:declared true` on the var's metadata.
- Fix `deftype` and `defrecord` inside non-top-level forms (e.g. `let`, `testing`) [#1936](https://github.com/babashka/babashka/issues/1936)
- Add `ns` field to `sci.lang.Var` for compatibility with code that accesses `.ns` on vars
- `ns-aliases` now returns identical namespace objects as `find-ns`
- `alias` now accepts namespace objects in addition to symbols
- `copy-var` and `copy-var*` now preserve `:private` metadata
- Add `proxy-super`, `proxy-call-with-super`, `update-proxy` and `proxy-mappings`
- Support functional interface (FI) adaptation for instance targets (e.g. `(let [^Predicate p even?] (.test p 42))`)
- Infer type tags from let binding values to binding names (e.g. `(let [^String s "foo", q s] (.length q))`)
- Fix `read` with `nil` or `false` as eof-value throwing instead of returning the eof-value
- Fix `letfn` with duplicate function names crashing with ClassCastException
- `macroexpand-1` now expands `(ClassName. args)` to `(new ClassName args)`, matching JVM Clojure
- Fix `ns-map` not reflecting vars that shadow referred vars (e.g. `(defn inc ...)`)
- `deftype` and `defrecord` no longer create vars for the type name — types are stored in the namespace's `:types` map, matching Clojure where deftype/defrecord create class mappings, not vars. `(resolve 'Foo)` returns a `sci.lang.Type` (not a var), and `#'Foo` throws "Unable to resolve var" as in Clojure.
- `defrecord` now expands to `deftype*` (like Clojure), with factory fns (`->Foo`, `map->Foo`) emitted directly in the macro expansion
- Fix `.getName` on custom types (`sci.lang.Type`) to return the fully qualified name (e.g. `"user.Foo"`), matching `Class.getName()` behavior. Also adds `alter-meta!` support on types.
- Fix incorrect type hint causing method resolution failure: `(let [^String x (StringBuilder. "hello")] (.capacity x))` now falls back to the actual runtime class when the type hint doesn't match
- `deftype` now macroexpands to `deftype*`, matching JVM Clojure, enabling code walkers like riddley
- `case` now macroexpands to JVM-compatible `case*` format, enabling tools like riddley and cloverage to work with SCI
- [#1935](https://github.com/babashka/babashka/issues/1935): support `source` for built-in vars by preserving `:file`, `:line`, `:column` metadata in `copy-var`
- Preserve `:tag` metadata in `copy-var`
- Support `:copy-meta-from` option in public `copy-var` API
- Fix NPE in `resolve` when called at runtime (e.g. inside a macro body during code walking) by skipping analysis-only idx machinery
- Fix `.method` on class objects (e.g. `(.getDeclaredField String "value")`) routing to static instead of instance method path
- `macroexpand-1` of `(.method ClassName)` now wraps class targets in `identity`, matching Clojure behavior
- `macroexpand-1` now accepts an optional env map as first argument, like `cljs.analyzer/macroexpand-1`
- Store current analysis context during macro invocation, enabling tools like riddley to access outer locals
- Support [#564](https://github.com/babashka/sci/issues/564): `this-as` in ClojureScript

## 0.12.51 (2025-02-07)

- Support `async/await` in ClojureScript. See [docs](https://github.com/babashka/sci/blob/master/doc/async-await.md).
- Support `hashCode` on `deftype`
- Fix [#931](https://github.com/babashka/sci/issues/931): support multiple `catch` in combination with `^:sci/error`

## 0.11.50 (2025-12-23)

- Add support for `:refer-global` and `:require-global`
- Add `println-str`
- Fix [#997](https://github.com/babashka/sci/issues/997): Var is mistaken for local when used under the same name in a `let` body
- Fix [#1001](https://github.com/babashka/sci/issues/1001): JS interop with reserved js keyword fails (regression of [#987](https://github.com/babashka/sci/issues/987))
- `sci.impl.Reflector` was rewritten into Clojure
- Fix [babashka/babashka#1886](https://github.com/babashka/babashka/issues/1886): Return a map when dissociating a
  record basis field.
- Fix [#1011](https://github.com/babashka/sci/issues/1011): reset ns metadata when evaluating ns form multiple times
- Fix for https://github.com/babashka/babashka/issues/1899
- Fix [#1010](https://github.com/babashka/sci/issues/1010): add `js-in` in CLJS
- Add `array-seq`

## 0.10.49 (2025-08-22)

- Fix regression introduced in [#987](https://github.com/babashka/sci/issues/987)
- Fix [#963](https://github.com/babashka/sci/issues/963): respect `:param-tags` on qualified instance method

## 0.10.48 (2025-08-21)

> [!IMPORTANT]
> This release contains a potentially breaking change for CLJS, see [#987](https://github.com/babashka/sci/issues/987)

- Add `*suppress-read*`
- Add `load-reader`
- Fix [#872](https://github.com/babashka/sci/issues/872): `*loaded-libs*` is now the single source of truth about loaded libs
- Fix [#981](https://github.com/babashka/sci/issues/981): respect type hint on instance method callee
- Add core dynamic vars like `*warn-on-reflection*` and bind them during
  `load-string` etc. such that `set!`-ing then in a `future` works.
- Fix [#984](https://github.com/babashka/sci/issues/984): support alternative `set!` syntax in CLJS
- Fix [#987](https://github.com/babashka/sci/issues/987): method or property name in interop should be munged
- Fix [#986](https://github.com/babashka/sci/issues/986): preserve error location for js static method
- Fix [#990](https://github.com/babashka/sci/issues/990): fix `merge-opts` with `:bindings` + deprecate `:bindings` (replaced by `:namespaces {'user ...}`)

## 0.10.47 (2025-06-27)

> [!IMPORTANT]
> This release contains a security fix

- Security issue: function recursion can be forced by returning internal keyword as return value
- Fix [#975](https://github.com/babashka/sci/issues/975): Protocol method should have :protocol var on metadata
- Fix [#971](https://github.com/babashka/sci/issues/971): fix `satisfies?` for protocol that is extended to `nil`
- Fix [#977](https://github.com/babashka/sci/issues/977): Can't analyze sci.impl.analyzer with splint

## 0.10.46 (2025-06-18)

> [!IMPORTANT]
> Important change regarding sandboxing!

When SCI is used to produce a function that contains operations on the context,
like `ns`, `def`, `intern`, `ns-unmap` etc. this function no longer holds on to
the context it was produced in. Example:

``` clojure
(require '[sci.core :as sci])
(def f (sci/eval-string "(fn [x] (intern 'user 'foo x))"))
(f 1) ;;=>
Execution error (IllegalStateException) at sci.ctx-store/get-ctx (ctx_store.cljc:30).
No context found in: sci.ctx-store/*ctx*. Please set it using sci.ctx-store/reset-ctx!
```

You can make these functions work by executing them within the scope of a `sci.ctx-store/with-ctx`:

``` clojure
(def ctx (sci/init {}))
(def f (sci/eval-string* ctx "(fn [x] (intern 'user 'foo x))"))
(sci.ctx-store/with-ctx ctx
  (f)) ;; works
```

This change was necessary to remove a bunch of "magic" from SCI where functions
that operated on the context closed over the context. This is no longer the
case. The reason that this feature was removed is that these special functions
took one extra argument, the context and therefore didn't work properly with
`with-redefs` where the user would substitute a function with the expected
number of arguments. I.e. this wouldn't work in SCI (and babashka) before the
change: `(with-redefs [intern my-intern] (intern 'foo 'bar))` since intern took
an extra (unexpected) context argument.

Functions that escape SCI evaluation that do not work on the context,
e.g. `assoc`, still work as before:

``` clojure
(require '[sci.core :as sci])
(def f (sci/eval-string "(fn [x] (assoc {} x x))"))
(f 1) ;;=> {1 1}
```

Other changes and fixes in this release:

- Fix [#957](https://github.com/babashka/sci/issues/957): `sci.async/eval-string+` should return promise with `:val nil` for ns form rather than `:val <Promise>`
- Fix [#959](https://github.com/babashka/sci/issues/959): Java interop improvement: instance method invocation now leverages type hints
- Bump edamame to `1.4.30`
- Give metadata `:type` key priority in `type` implementation
- Fix [#967](https://github.com/babashka/sci/issues/967): `ns-name` should work on symbols
- Fix [#969](https://github.com/babashka/sci/issues/969): `^:clojure.core/eval-file` metadata should affect binding of `*file*` during evaluation
- Sync `sci.impl.Reflector` with changes in `clojure.lang.Reflector` in clojure 1.12.1
- Fix `:static-methods` option for class with different name in host
- Fix [#973](https://github.com/babashka/sci/issues/973): support `with-redefs` on core vars, e.g. `intern`. The fix for this
  issue entailed quite a big refactor of internals which removes "magic"
  injection of ctx in core vars that need it.
- Add `unchecked-set` and `unchecked-get` for CLJS compatibility

## 0.9.45 (2025-03-11)

- Fix [#942](https://github.com/babashka/sci/issues/942): improve error location of invalid destructuring
- Add `volatile?` to core vars
- Fix [#950](https://github.com/babashka/sci/issues/950): interop on local in CLJS
- Bump edamame to `1.4.28`

## 0.9.44 (2024-10-17)

- Fix [#917](https://github.com/babashka/sci/issues/917): support new Clojure 1.12 Java interop: `String/new`, `String/.length` and `Integer/parseInt` as fns
- Fix [#925](https://github.com/babashka/sci/issues/925): support new Clojure 1.12 array notation: `String/1`, `byte/2`
- Fix [#926](https://github.com/babashka/sci/issues/926): Support `add-watch` on vars in CLJS
- Support `aset` on primitive array using reflection
- Fix [#928](https://github.com/babashka/sci/issues/928): record constructor supports optional meta + ext map
- Fix [#934](https://github.com/babashka/sci/issues/934): `:allow` may contain namespaced symbols
- Fix [#937](https://github.com/babashka/sci/issues/937): throw when copying non-existent namespace
- Update `sci.impl.Reflector` (used for implementing JVM interop) to match Clojure 1.12

## 0.8.43 (2024-08-06)

- Fix shadow-cljs warnings

## 0.8.42 (2024-07-23)

- Fix [#626](https://github.com/babashka/sci/issues/626): add `cljs.core/exists?`
- Fix [#906](https://github.com/babashka/sci/issues/906): `merge-opts` loses `:features` or previous context
- Fix [#923](https://github.com/babashka/sci/issues/923): check for duplicate keys in dynamic set or map literals
- Fix [#919](https://github.com/babashka/sci/issues/919): `:js-libs` + `refer` + `rename` clashes with core var
- Add `hash-ordered-coll`
- `read-string` should use non-indexing reader for compatibility
- Bump edamame

## 0.8.41 (2023-11-24)

- Bump edamame to 1.3.23
- [#889](https://github.com/babashka/sci/issues/889): allow `(def foo/foo 1)` when inside namespace `foo`
- [#891](https://github.com/babashka/sci/issues/891): reset file metadata on var when it's re-evaluated from other file
- [#893](https://github.com/babashka/sci/issues/893): expose `sci.async/eval-form` and `sci.async/eval-form+`
- Improve `sci.async/eval-string`, respect top-level `do` forms
- Add experimental new `:static-methods` option to override how static methods get evaluated.
- Expose `destructure`
- Macroexpand `(.foo bar)` form
- Optimize `deref`, `swap!`, `reset!` for host values
- Add `time` macro to core namespace
- [#896](https://github.com/babashka/sci/issues/896): allow `catch` to be used as var name

## 0.8.40 (2023-06-28)

- [#888](https://github.com/babashka/sci/issues/888): add `eval-string+` with explicit initial `:ns` and explicit last active `:ns` in return value
- [#683](https://github.com/babashka/sci/issues/683): better error message when trying to recur across try
- [#884](https://github.com/babashka/sci/issues/884): preserve error location in future with `:sci/error`
- [#886](https://github.com/babashka/sci/issues/886): support `:require-macros` in CLJS

## 0.7.39 (2023-03-07)

- [#874](https://github.com/babashka/sci/issues/874): Keyword arguments as map support for CLJS
- Mutable deftype fields can be marked as such with `^:volatile-mutable` in CLJS
- Fix `.toString` implementation on `deftype`
- Resolve JS library alias via imported 'class'
- Fix babashka issue 1501: equals on deftype
- Honor `:ns-aliases` for built-in libs
- Fix issue with copy-ns + protocol
- Support `:sci/macro` for copy-ns and copy-var for copying macro functions
- Fix [#876](https://github.com/babashka/sci/issues/876): SCI analysis too eager when looking up class
- Optimizations with respect to looking up static fields

## 0.7.38 (2023-02-07)

- Add `sci/add-js-lib!` for adding js libraries including corresponding `:js-libs` init option
- Speed up Java interop around 5x by caching method lookups
- Allow destructucturing in CLJS `defmethod`
- [#862](https://github.com/babashka/sci/issues/862): fix JS constructor from class in CLJS namespace
- Improve error location in macroexpansion
- [#867](https://github.com/babashka/sci/issues/867): Support `add-watch` and `remove-watch` on `sci.lang.Var`
- [#648](https://github.com/babashka/sci/issues/648): implement `*loaded-libs*` and `(loaded-libs)`
- Expose new `parse-next+string` function
- Support qualified method names in `proxy` while ignoring the namespace
- Support `read` with non-indexing reader, fixes babashka/babashka#1465
- Improve top level macro expansion error location
- Fix pprinting vars
- Add `reader-conditional` to core vars
- Fix [#babashka/1482](https://github.com/babashka/babashka/issues/1482): make loading of libs thread safe

## 0.6.37 (2022-12-20)

- [#839](https://github.com/babashka/sci/issues/839): Performance improvement for method calls in CLJS, like `(Math/sin)` and `(.substring "foo" 0 1)`, around 5 - 7x faster
- Performance improvement when calling anonymous `fn`
- Improve `case` performance
- [#855](https://github.com/babashka/sci/issues/855): Property access in JS doesn't throw when intermediate value is `nil`
- [#842](https://github.com/babashka/sci/issues/842): Error metadata missing on some interop calls ([@bobisageek](https://github.com/bobisageek))
- [#856](https://github.com/babashka/sci/issues/856): fix `#queue [1 2 3]` literal
- Implement `lazy-seq` as macro
- Implement `ns` as macro
- [#844](https://github.com/babashka/sci/issues/844): Don't resolve `cljs.core/inc` in JVM env
- Add `case` as a macro and `case*` as special form, rather than having `case` as special form
- Implement `and` and `or` as macros
- Implement `fn`, `defn` and `defmacro` as macros, while keeping `fn*` as special form
- Implement `loop` as macro, while supporting `loop*` as special form
- Implement `let` as macro, while supporting `let*` as special form
- Fix js type hint on `await` ([@mhuebert](https://github.com/mhuebert))
- Convert libsci scripts to bb tasks, include in CI multi-os ([@ikappaki](https://github.com/ikappaki))
- Bump edamame (Clojure parser)
- Fix benchmarking code
- Fix for `SCI_ELIDE_VARS`

## 0.5.36 (2022-11-14)

- Revert commit that fixed [#832](https://github.com/babashka/sci/issues/832)
  since it caused more issues than it solved. See
  [here](https://github.com/babashka/sci#troubleshooting) for workaround.

## 0.5.35 (2022-11-14)

- [#817](https://github.com/babashka/sci/issues/817): mutation of `deftype` field should be visible in protocol method
- [#816](https://github.com/babashka/sci/issues/816): restore recur target exception in do
- [#819](https://github.com/babashka/sci/issues/819): don't use metadata in record implementation
- [#831](https://github.com/babashka/sci/issues/831): preserve location of `throw` in stack trace
- Drop name metadata from conditionally defined var
- Implement `in-ns` as function rather than built-in ([@SignSpice](https://github.com/SignSpice))
- [#832](https://github.com/babashka/sci/issues/832): reload analyzer API within CLJS to ensure `ns-publics` and `resolve` are available
- Optimize analysis and evaluation of `fn`
- Add more docstrings to built-in (core) macros and vars ([@mhuebert](https://github.com/mhuebert))
- Add `array`

## v0.5.34 (2022-10-18)

- Performance optimizations for `let` (up to 8x faster)
- [babashka/babashka#1340](https://github.com/babashka/babashka/issues/1340): Add arglists/docstring to protocol methods ([@bobisageek](https://github.com/bobisageek))
- [#801](https://github.com/babashka/sci/issues/801): preserve location metadata for vars defined in macro-expansion
- Add new `var->symbol` API function in `sci.core`
- Add new `resolve` API function in `sci.core`
- Expose `*print-namespace-maps*` from `sci.core` ([@ghoseb](https://github.com/ghoseb))
- Internal simplifications for `and`, `or` and `do`

## v0.4.33 (2022-09-15)

- [#791](https://github.com/babashka/sci/issues/791): Fix friendly arity exception messages for Clojure 1.10, 1.11 ([@lread](https://github.com/lread))
- [#794](https://github.com/babashka/sci/issues/794): Support for `IPrintWithWriter` for custom types in CLJS
- Add `ns-unalias` ([@eerohele](https://github.com/eerohele))
- Resolve record name with dot: `Foo.`
- Implement `addWatch` / `removeWatch` noops on SCI vars to prevent segfault in native images
- Improvements to error locations in exceptions
- Fix type hints on locals with same names ([@lread](https://github.com/lread))
- Add `demunge` in CLJS ([@sirwobin](https://github.com/sirwobin))
- [#785](https://github.com/babashka/sci/issues/785): `satisfies?` finds protocols that have no methods ([@lilactown](https://github.com/lilactown))
- [#781](https://github.com/babashka/sci/issues/781), [#782](https://github.com/babashka/sci/issues/782) and [#783](https://github.com/babashka/sci/issues/783): extend protocols to JS built ins using CLJS "type symbols", fix extending protocols to default and `Object` ([@lilactown](https://github.com/lilactown))
- Add `keyword-identical?` in CLJS
- Fix `deftype` mutable fields for CLJS
- `sci.ctx-store`: a place to store the context so it's available for `sci.configs` to use. See [docs](https://github.com/babashka/sci/blob/master/API.md#scictx-store).
- Make loading `cljs.analyzer.api` more reliable
- Don't partial-ize ctx-needing vars that aren't built-in
- [#774](https://github.com/babashka/sci/issues/774): make interpreter stacktrace available on exception if annotated with `^:sci/error`
- Allow unrestricted access with `set!` in CLJS if `sci.core/enable-unrestricted-access` has been called.
- Don't eval metadata on `defn` expression
- Add `hash-combine`
- [#729](https://github.com/babashka/sci/issues/729): mutable fields in deftype

## v0.3.32

- [#767](https://github.com/babashka/sci/issues/767): Reduce advanced compiled JS output with about 20% (~900kb -> ~740kb)
- [#768](https://github.com/babashka/sci/issues/768): copy `:dynamic` metadata in `copy-ns`
- [#771](https://github.com/babashka/sci/issues/771): Fix `or` with more than 20 args

## v0.3.31

- Fix `sci/copy-ns*`, the name was not copied correctly :(

## v0.3.30

- Support globally valid `:ns-aliases` for mapping e.g. `clojure.test` to `cljs.test`
- New [`copy-var*`](https://github.com/babashka/sci/blob/master/API.md#copy-var-1) API function
- [#755](https://github.com/babashka/sci/issues/755): make `sci.lang.Var` part of public API
- [#755](https://github.com/babashka/sci/issues/755): make `sci.lang.Namespace` part of public API
- Add [`add-namespace!`](https://github.com/babashka/sci/blob/master/API.md#add-namespace) API function
- Fix invalid arity problem in CLJS macros with arity >= 20
- Bump [edamame](https://github.com/borkdude/edamame) to v1.0.0
- [#762](https://github.com/babashka/sci/issues/762), [#731](https://github.com/babashka/sci/issues/731): print via global `print-method` and `print-dup` methods, don't allow by default
- [#733](https://github.com/babashka/sci/issues/733): do not allow to change meta on built-in macro
- Various `defrecord` improvements (equality, metadata preservation)
- [#738](https://github.com/babashka/sci/issues/738): dotted simple symbol should remain unresolved
- [#741](https://github.com/babashka/sci/issues/741): preserve closed over value analysis when using fixed + varargs arity
- [#739](https://github.com/babashka/sci/issues/739): `satisfies?` does not recognize marker protocol on record
- [#740](https://github.com/babashka/sci/issues/740): simple-dispatch on records
- [#743](https://github.com/babashka/sci/issues/743): `satisfies?` of marker protocol via `extend-`{`type`, `protocol`}
- [#744](https://github.com/babashka/sci/issues/744): syntax quote for records should return class representation
- [#745](https://github.com/babashka/sci/issues/745): syntax quote of imported class
- [#747](https://github.com/babashka/sci/issues/747): provide default pprint impl for SCI records
- [#748](https://github.com/babashka/sci/issues/748): fix async refer
- [#757](https://github.com/babashka/sci/issues/757): fix simultaneous async evaluations
- Record types are now an instance of `sci.lang.Type`
- [#763](https://github.com/babashka/sci/issues/763): record in syntax quote resolves to `sci.lang.Type`
- [#751](https://github.com/babashka/sci/issues/751): defprotocol returns symbol

## v0.3.5

- [#711](https://github.com/babashka/sci/issues/711): support `*print-dup*`
- [#712](https://github.com/babashka/sci/issues/712): destructuring in protocol impl not working
- [#715](https://github.com/babashka/sci/issues/715): allow property access on vars in CLJS
- Add `->Eduction`
- Expose `print-err-fn` in SCI core API
- add `:name` metadata via helper functions and use metadata for var names
- Improve error reporting for `let*` and `try`
- [#714](https://github.com/babashka/sci/issues/714): Improve instance member call parity with Clojure/JVM
-  Default `*read-eval*` / `sci/read-eval` to false
- Expose `all-ns` and `find-ns` in `sci/core`
- Fix for `copy-ns` when var has no metadata
- Add `add-class` and `add-import` API functions in `sci/core`
- `sci.async`: EXPERIMENTAL namespace for async evaluation in CLJS

## v0.3.4

- Restore compatibiliy with self-hosted CLJS (e.g. planck)
- Add CLJS `*print-err-fn*` var

## v0.3.3

### New

- [#382](https://github.com/babashka/sci/issues/382): Add `*clojure-version*` and `(clojure-version)`
- Support `:sigs` on protocol map
- Add `unchecked-dec`

### Enhancements

- [#689](https://github.com/babashka/sci/issues/689): Reified object doesn't get handled for fallback protocol impl
- [#692](https://github.com/babashka/sci/issues/692): extending `Object` with protocol doesn't work on records
- [#693](https://github.com/babashka/sci/issues/693): extend protocol to `IRecord` doesn't work on SCI records
- [#695](https://github.com/babashka/sci/issues/695): `(identical? [] [])` works
- [#700](https://github.com/babashka/sci/issues/700): `loop` doesn't expand in fully qualified `let`
- [#696](https://github.com/babashka/sci/issues/696): add `let*` special form
- [#702](https://github.com/babashka/sci/issues/702): require `cljs.analyzer.api` for `sci/copy-ns`

## v0.3.2

- [#665](https://github.com/babashka/sci/issues/665): expose `*assert*`
- Drop location metadata from symbols
- [#687](https://github.com/babashka/sci/issues/687): `declare` as macro
- [#684](https://github.com/babashka/sci/issues/684): support `print-method` on records

## v0.3.1

### Enhancements

- Fix [#680](https://github.com/babashka/sci/issues/680): allow expression in class position of `new` in JS targets
- Performance improvements

## v0.3.0

### Enhancements

- [#416](https://github.com/babashka/sci/issues/416): mutable arrays for bindings. Takes care of approx. 2-4x speedup in loops (depending on environment).
- Performance improvements for varargs function invocations.

### Changes

- Remove `:disable-arity-checks` option. Arity checks are now always taken care of
  by the host environment and SCI does not do any special handling. This means
  that in JS environments there will be no arity checking regardless of this
  option. This change was introduced for better performance.

## v0.2.9

- Feature: add `halt-when`, `pop!`, `array?`, `js-delete`, `object?` and `undefined?`
- Feature [#616](https://github.com/babashka/sci/issues/616): `:as-alias` support
- Fix [#498](https://github.com/babashka/sci/issues/498): Cannot recur from non-tail position
- Fix [#653](https://github.com/babashka/sci/issues/653): Improve error message for higher order function arity exception.
- Fix [#655](https://github.com/babashka/sci/issues/655): `merge-opts` should overwrite existing var
- Fix [#660](https://github.com/babashka/sci/issues/660): In JS you can throw and catch anything
- Fix [#664](https://github.com/babashka/sci/issues/664): cannot take value of macro `->`
- Fix [#659](https://github.com/babashka/sci/issues/659): meta evaluation order ([@erdos](https://github.com/erdos))
- Fix [#666](https://github.com/babashka/sci/issues/666): use `js/Reflect` when calling instance function, adds compatibility with GraalVM JS Polyglot
- Fix [#673](https://github.com/babashka/sci/issues/673): use `js/Reflect` when calling constructor, adds compatibility with GraalVM JS Polyglot
- Fix [#677](https://github.com/babashka/sci/issues/677): Fix `macroexpand` for `defrecord`
- Fix function with arity 15
- Fix macro which expands in `defrecord` + protocol which invokes record constructor

## v0.2.8

- Prefer metadata implementation override over `extend-protocol` [#378](https://github.com/babashka/sci/issues/378)
- Prefer metadata implementation in `extend` `extend-protocol` [#378](https://github.com/babashka/sci/issues/378)
- Make constructors in CLJS more dynamic [#624](https://github.com/babashka/sci/issues/624)
- Support Object toString override on defrecord [#627](https://github.com/babashka/sci/issues/627)
- Bump edamame to `0.0.18`
- Add `copy-ns` macro
- `clojure.core/read` improvements [#663](https://github.com/babashka/sci/issues/663)
- `clojure.core/read` can read with standard `PushbackReader`
- Support `*read-eval*`
- Support `*default-data-reader-fn*`
- Support `*reader-resolver*`
- Intern fails to rebind a referred var if already present in config [#637](https://github.com/babashka/sci/issues/637)
- Support adding protocol for satisfies check [#638](https://github.com/babashka/sci/issues/638)
- Add `reader-conditional?`
- Add CLJS `random-uuid?`
- Add `clojure.test/test`
- Expose `doseq` and `for` as normal macros ([@erdos](https://github.com/erdos))
- Fix `declare` with dynamic var [#630](https://github.com/babashka/sci/issues/630) ([@erdos](https://github.com/erdos))
- Support `ns` `:require` with string instead of symbol ([@djblue](https://github.com/djblue))
- Add `inst-ms`
- Fix `resolve` on class method (should return `nil`) [#647](https://github.com/babashka/sci/issues/647)
- Support getting instance fields from JVM classes
- Add `to-array-2d`, `aclone`, `reduce` and `amap` [#650](https://github.com/babashka/sci/issues/650) ([@MrEbbinghaus](https://github.com/MrEbbinghaus))

## v0.2.7

This release focuses on:

- Improvements regarding CLJS compatibility (interop, js literals, printing via `*print-fn*`)
- Adding more dynamic vars related to printing
- Exposing `sci/stacktrace` and `sci/format-stacktrace` for getting a stacktrace
  from a SCI exception. This allows you to build an error report like babashka
  and similar tools built with SCI.

The changes per issue:

- Fix function reference equality
  [#587](https://github.com/babashka/sci/issues/587)
- Don't convert Clojure values to JS values automatically in interop
  [#602](https://github.com/babashka/sci/issues/602)
- Calling comment with 49 (or more) args fails in CLJS [#603](https://github.com/babashka/sci/issues/603)
- Fix stacktrace for invalid import [#589](https://github.com/babashka/sci/issues/589)
- Add `js-keys`
- Support `create-ns`
- Varify more core vars ([@bobisageek](https://github.com/bobisageek))
- Fix constructor call of class added via imports
- Keep `:disable-arity-checks` after merge-opts
- Add `*flush-on-newline*`
- Add `*print-readably*`
- Support `:clojure.core/eval-file` metadata
- reify form from macro doesn't evaluate correctly [#609](https://github.com/babashka/sci/issues/609)
- Handle js literals in the same way as ClojureScript [#610](https://github.com/babashka/sci/issues/610)
- Control printing in CLJS via `*print-fn*` and via API `sci/print-fn` rather
  than `*out*` [#365](https://github.com/babashka/sci/issues/365)
- Make stacktrace logic public [#590](https://github.com/babashka/sci/issues/590)

## v0.2.6

- Use `IllegalArgumentException` in `case` when providing duplicate dispatch values
- Improve error message when protocol not found for class
- Add `thread-bound?` predicate [#560](https://github.com/babashka/sci/issues/560)
- Allow `set!` to mutate objects in CLJS [#563](https://github.com/babashka/sci/issues/563)
- Experimental `SCI_ELIDE_VARS` environment variable for smaller CLJS bundle size
- Support trailing metadata in `defn` [#567](https://github.com/babashka/sci/issues/567)
- GC improvement: don't hang on to all external bindings in closure
- Several performance improvements
- Expose `intern` in core API
- Several fixes regarding `try`/`catch` in CLJS [#583](https://github.com/babashka/sci/issues/583), [#584](https://github.com/babashka/sci/issues/584), [#585](https://github.com/babashka/sci/issues/585)
- `case` expression generated by macro doesn't work correctly [#586](https://github.com/babashka/sci/issues/586)

## v0.2.5

### Enhancements / fixes

- Fix metadata on non-constant map literal expression [#546](https://github.com/babashka/sci/issues/546)
- Support `:reload-all` [#552](https://github.com/babashka/sci/issues/552)
- Support new kwargs handling from 1.11.0 [#553](https://github.com/babashka/sci/issues/553).
- Allow dynamic `:doc` on `def`/`defn` [#554](https://github.com/babashka/sci/issues/554).
- Fix metadata on nested evaluated map [#555](https://github.com/babashka/sci/issues/555)
- Bug with protocol methods in record where later arg overrides "this" [#557](https://github.com/babashka/sci/issues/557)
- Support :rename in :refer-clojure [#558](https://github.com/babashka/sci/issues/558)
- Add `aset-...`, `delay?`, `bit-clear`
- Add `bound-fn` and `bound-fn*`
- Add arg count check for `clojure.core/for`

## v0.2.4

### New

- Detect cyclic load dependencies [#531](https://github.com/babashka/sci/issues/531)
- Add `force`
- Add `dissoc!` ([@wilkerlucio](https://github.com/wilkerlucio))

### Enhancements / fixes

- BREAKING: Do not merge ex-data into sci error [#534](https://github.com/babashka/sci/issues/534) ([@GreshamDanielStephens](https://github.com/GreshamDanielStephens))
- Pick fn arity independent of written order [#532](https://github.com/babashka/sci/issues/532) ([@GreshamDanielStephens](https://github.com/GreshamDanielStephens))
- `(instance? clojure.lang.IAtom 1)` returns `true` [#537](https://github.com/babashka/sci/issues/537)
- Fix `ns-unmap` on referred var [#539](https://github.com/babashka/sci/issues/539)

## v0.2.3

### Enhancements / fixes

- if with falsy literal returns nil [#529](https://github.com/babashka/sci/issues/529)

## v0.2.2

### Enhancements / fixes

- Fix error reporting in case of arity error [#518](https://github.com/babashka/sci/issues/518)
- Shadowing record field names in protocol functions [#513](https://github.com/babashka/sci/issues/513)
- Fix destructuring in protocol method for record [#512](https://github.com/babashka/sci/issues/512)
- Faster processing of maps, sets and vectors [#482](https://github.com/babashka/sci/issues/482)
- Prioritize current namespace vars in syntax quote [#509](https://github.com/babashka/sci/issues/509)
- Fix ns-publics to not include refers [#520](https://github.com/babashka/sci/issues/520)
- Add `refer-clojure` macro [#519](https://github.com/babashka/sci/issues/519)
- Syntax quote resolves referred var incorrectly [#526](https://github.com/babashka/sci/issues/526)
- Priorize referred vars over vars in current ns [#527](https://github.com/babashka/sci/issues/527)

## v0.2.1

### Enhancements / fixes

- Improvements for using `type` on `defrecord` [#492](https://github.com/babashka/sci/issues/492)
- Deref vars at analysis time that have `:inline` metadata in Clojure [#483](https://github.com/babashka/sci/issues/483)
- Keep only location metadata for seqs and symbols [#488](https://github.com/babashka/sci/issues/488)
- Conditionally defined vars should not have metadata [#496](https://github.com/babashka/sci/issues/496)
- Fix interop on map [#506](https://github.com/babashka/sci/issues/506)
- Performance improvements [#500](https://github.com/babashka/sci/issues/500), [#502](https://github.com/babashka/sci/issues/502), [#504](https://github.com/babashka/sci/issues/504)
- Fix shadow-cljs warnings [#499](https://github.com/babashka/sci/issues/499)

## v0.2.0

Thanks for contributing to this release:

[@lread](https://github.com/lread), [@patrick-galvin](https://github.com/patrick-galvin), [@SevereOverfl0w](https://github.com/SevereOverfl0w), [@djblue](https://github.com/djblue), [@kwrooijen](https://github.com/kwrooijen), [@sogaiu](https://github.com/sogaiu), [@joinr](https://github.com/joinr), [@RickMoynihan](https://github.com/RickMoynihan), [@galdober](https://github.com/galdober)

### Breaking changes

- Removed `:realize-max` and `:preset :termination-safe`. In the light of
  [#348](https://github.com/babashka/sci/issues/348) it would be misleading to
  claim that sci can guarantee termination within reasonable time.

### New

- Add `class?`, `iterator-seq`, `remove-watch`, `realized?`, `clojure.walk/macroexpand-all`, `find-var`, `lazy-cat`, `bound?`, `*print-namespace-maps*`, `get-thread-bindings`, `var-get`, `var-set`, `with-local-vars`
- Add `fork` API function [#369](https://github.com/babashka/sci/issues/369)
- Add API functions for parsing code and evaluating forms: `sci.core/reader`,
  `sci.core/parse-string`, `sci.core/parse-next`, `sci.core/eval-form` [#404](https://github.com/babashka/sci/issues/404)
- Support implementing `IDeref`, `IAtom`, `IAtom2` (and CLJS equivalents) [#401](https://github.com/babashka/sci/issues/401)
- Add API vars `print-meta`, `print-level` which can be used with
  `sci.core/binding` to control the dynamic var equivalent in sci programs
- Support calling `symbol` on a var [#453](https://github.com/babashka/sci/issues/453)
- `:disable-arity-checks` option: when used, sci behaves similarly to CLJS/JS by
  not checking the provided number of arguments and allowing less or more for
  single and fixed arity functions
  [#460](https://github.com/babashka/sci/issues/460)

### Enhancements / fixes

- Alter-var-root uses thread-bound value to update [#359](https://github.com/babashka/sci/issues/359)
- Eval metadata on var created with defn [#371](https://github.com/babashka/sci/issues/371)
- Metadata fn on var f fails if referring to f [#363](https://github.com/babashka/sci/issues/363)
- Fix missing protocol methods [#367](https://github.com/babashka/sci/issues/367) ([@patrick-galvin](https://github.com/patrick-galvin))
- Support multiple methods of protocol on defrecord
- Allow re-binding of core vars with clojure.core/with-redefs [#375](https://github.com/babashka/sci/issues/375)
- Fix false dynamic binding [#379](https://github.com/babashka/sci/issues/379)
- Don't eval record returned from reader function [#386](https://github.com/babashka/sci/issues/386)
- Implement `->` and `as->` as normal macros [#390](https://github.com/babashka/sci/issues/390), [#462](https://github.com/babashka/sci/issues/462) ([@kwrooijen](https://github.com/kwrooijen))
- `defn` should not introduce local for name in body [#384](https://github.com/babashka/sci/issues/384)
- Fix wrong arity in error message when calling macro [#392](https://github.com/babashka/sci/issues/392)
- Throw when trying to redefine referred var [#398](https://github.com/babashka/sci/issues/398)
- Fix for `use` [120175f](https://github.com/babashka/sci/commit/120175f2efc0328e88a832e792db342a70558806)
- Fix importing protocol classes from namespaces with hyphens [#410](https://github.com/babashka/sci/issues/410)
- Performance enhancements [#415](https://github.com/babashka/sci/issues/415), [#452](https://github.com/babashka/sci/issues/452), [#468](https://github.com/babashka/sci/issues/468), [#470](https://github.com/babashka/sci/issues/470), [#472](https://github.com/babashka/sci/issues/472), [#473](https://github.com/babashka/sci/issues/473), [#475](https://github.com/babashka/sci/issues/475), [#478](https://github.com/babashka/sci/issues/478), [#480](https://github.com/babashka/sci/issues/480)
- Support top-level do emitted from macro [#421](https://github.com/babashka/sci/issues/421)
- Support map constructor for maps [#431](https://github.com/babashka/sci/issues/431)
- Partial support for multiple reified classes [323a257](https://github.com/babashka/sci/commit/323a2574ec4d59a0544a829c1fa529fcbc110140)
- Fix calling literal symbol babashka/babashka#622
- Allow user-defined vars when def is allowed [#434](https://github.com/babashka/sci/issues/434)
- Fix default destructuring with false [#436](https://github.com/babashka/sci/issues/436)
- Fix reflection warning in multimethods code [#437](https://github.com/babashka/sci/issues/437) ([@galdober](https://github.com/galdober))
- Support nested libspecs [#399](https://github.com/babashka/sci/issues/399)
- Aliases in protocol functions should work [#440](https://github.com/babashka/sci/issues/440)
- Allow users to override :line metadata [#443](https://github.com/babashka/sci/issues/443)
- Support second arg (env) in `resolve`
- Preserve and eval reader meta on coll literals and functions [#447](https://github.com/babashka/sci/issues/447), [#448](https://github.com/babashka/sci/issues/448)
- Fix #js object reading [#449](https://github.com/babashka/sci/issues/449)
- Support unmap for imported classes [#432](https://github.com/babashka/sci/issues/432)
- Fix for reader conditional parsing borkdude/edamame#65
- Dotted field access for JS interop [#450](https://github.com/babashka/sci/issues/450)
- Syntax checks for binding [#458](https://github.com/babashka/sci/issues/458)
- Add `boolean?` to constant check [#465](https://github.com/babashka/sci/issues/465) ([@kwrooijen](https://github.com/kwrooijen))
- Check macro var value at analysis time [#467](https://github.com/babashka/sci/issues/467)
- Excluded clojure var still gets resolved to in syntax quote [#466](https://github.com/babashka/sci/issues/466)

## v0.1.0 (2020-06-16)

Thank to [@jeroenvandijk](https://github.com/jeroenvandijk), [@jjttjj](https://github.com/jjttjj), [@justone](https://github.com/justone), [@sogaiu](https://github.com/sogaiu) and [@armincerf](https://github.com/armincerf) for
contributing.

### New

- Implement hierarchies (`derive` etc.) [#237](https://github.com/babashka/sci/issues/237)
- Implement multimethods [#236](https://github.com/babashka/sci/issues/236)
- Add `ns-interns`, `ns-imports`, `ns-refers`, `ns-map`, `all-ns`
- Add `do-template`
- Add `clojure.edn` namespace
- Add `promise` and `deliver` ([@jeroenvandijk](https://github.com/jeroenvandijk))
- Add `:readers` option to support data readers ([@jjttjj](https://github.com/jjttjj))
- Add `tagged-literal`
- Add `when-some` and `if-some` ([@justone](https://github.com/justone))
- Add `re-matcher`
- Add `re-groups` ([@sogaiu](https://github.com/sogaiu))
- Implement `read-string` + `eval` [#285](https://github.com/babashka/sci/issues/285)
- Add `ns-unmap` ([@sogaiu](https://github.com/sogaiu))
- Support `*print-length*` [#294](https://github.com/babashka/sci/issues/294)
- Add `while` macro [#296](https://github.com/babashka/sci/issues/296)
- Add `clojure.repl/find-doc` [#304](https://github.com/babashka/sci/issues/304)
- Add `clojure.repl/apropos` [#317](https://github.com/babashka/sci/issues/317)
- Add `memoize`
- Add `load-string` [#307](https://github.com/babashka/sci/issues/307)
- Add `clojure.repl/pst`
- Add `with-bindings` macro [#289](https://github.com/babashka/sci/issues/289)
- Add `ns-resolve`
- Add `clojure.core/read` [#317](https://github.com/babashka/sci/issues/317)
- Add `remove-ns` [#318](https://github.com/babashka/sci/issues/318)
- Add `requiring-resolve` [#316](https://github.com/babashka/sci/issues/316)
- Add `tagged-literal?` function ([@armincerf](https://github.com/armincerf))
- Support `with-redefs` [#325](https://github.com/babashka/sci/issues/325)
- New `create-ns`, `new-macro-var`, `copy-var`, `init` and `eval-string*` API functions
- Add `enumeration-seq`
- Add `bean`
- Support GraalVM java11 [#332](https://github.com/babashka/sci/issues/332)
- Support `*print-meta*` [#334](https://github.com/babashka/sci/issues/334)
- Support `clojure.core/intern` [#336](https://github.com/babashka/sci/issues/336)
- Defprotocol and defrecord support [#279](https://github.com/babashka/sci/issues/279), [#319](https://github.com/babashka/sci/issues/319)
- Add `double-array` and `short-array`
- Add support for `*print-level*`

## Enhancements / fixes

- Elide metadata from function results (this makes calling evaluated functions
  from JavaScript easier) [#259](https://github.com/babashka/sci/issues/259)
- Eval metadata on vars (e.g. `(def ^{:test (fn [] \"foo\")} x)`).
- Syntax check on amount of args for `if` ([@jeroenvandijk](https://github.com/jeroenvandijk))
- Support namespace metadata [#269](https://github.com/babashka/sci/issues/269)
- `require` can now be used as a function
- `find-ns` should return `nil` for non-existent namespace [#299](https://github.com/babashka/sci/issues/299)
- Mark `dotimes` as termination-safe [#298](https://github.com/babashka/sci/issues/298)
- Fix metadata on syntax-quoted values [#301](https://github.com/babashka/sci/issues/301)
- Add support for `:refer :all` in namespace form [#297](https://github.com/babashka/sci/issues/297)
- Support `:rename` in `:require` [#303](https://github.com/babashka/sci/issues/303)
- Add support for `use` [#302](https://github.com/babashka/sci/issues/302)
- `resolve` can now be used a function
- `loop` bindings can refer to previous ones
- JS interop improvements [#312](https://github.com/babashka/sci/issues/312)
- Fix handling `atom` with metadata [#314](https://github.com/babashka/sci/issues/314)
- Fix unqualified binding of `when` and `nth` in `for` macro
- More JS interop improvements ([@jeroenvandijk](https://github.com/jeroenvandijk))
- Fix for variadic recur [#321](https://github.com/babashka/sci/issues/321)
- Fix for associative destructuring ([commit](https://github.com/babashka/sci/commit/438ec15798f319f232d789b74b04ac25f15d540b))
- Add syntax check for `ns` macro: first arg is required and should be symbol
- Fix dynamic binding for functions
- Fix parser line numbers when using shebang
- Remove Java API, don't include AOT-ed sources in release
- Preserve location information in error when `NullPointerException` occurs
- Support alternative field access syntax `(. Integer -SIZE)` [#339](https://github.com/babashka/sci/issues/339)
- Check syntax of `def` and report too many arguments [#340](https://github.com/babashka/sci/issues/340)
- Fix alternative field access syntax `(Integer/SIZE)`
- Fix resolving var from other namespace via refer

## Prior to v0.1.0

Details about releases prior to v0.1.0 can be found
[here](https://github.com/babashka/sci/releases).

## Breaking changes

### Unreleased

- `enable-unrestricted-access!` now throws. Use the `:unrestricted` option of `init` or `eval-string` instead.
- The `sci.impl.unrestrict` namespace and its `*unrestricted*` dynamic var are removed. Do not rely on `sci.impl` namespaces: they are implementation detail.

### 0.2.4

-  Do not merge ex-data into sci error [#534](https://github.com/babashka/sci/issues/534)

### >= 0.1.0

- Removed `:realize-max` and `:preset :termination-safe`. In the light of
  [#348](https://github.com/babashka/sci/issues/348) it would be misleading to
  claim that sci can guarantee termination within reasonable time.

### v0.0.12

- `:row` and `:col` metadata have been renamed to `:line` and `:column` to be
  more compatible with Clojure.

### v0.0.11

- macros provided via options (functions marked with `:sci/macro` metadata) now
  have two additional arguments at the start: `&env` and `&form`.
