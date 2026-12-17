(ns sci.impl.namespaces
  {:no-doc true}
  (:refer-clojure :exclude [ex-message ex-cause eval read
                            read-string require
                            use load-string load-reader
                            *1 *2 *3 *e #?(:cljs type)
                            bound-fn* with-bindings*
                            vswap!
                            #?(:cljs this-as)
                            clojure-version
                            print-method
                            print-dup
                            #?(:cljs alter-meta!)
                            memfn
                            time
                            exists? js-in
                            req! some-vals selector merge])
  (:require
   #?@(:cljd [] :clj [[borkdude.graal.locking]])
   #?(:cljd [cljd.edn :as edn]
      :clj [clojure.edn :as edn]
      :cljs [cljs.reader :as edn])
   #?@(:cljd [] :clj [[clojure.java.io :as jio]])
   #?@(:cljd [] :clj [[sci.impl.proxy :as proxy]])
   #?(:cljd [sci.impl.copy-vars :refer [copy-core-var copy-var macrofy new-var avoid-method-too-large]]
      :clj [sci.impl.copy-vars :refer [copy-core-var copy-var macrofy new-var avoid-method-too-large]]
      :cljs [sci.impl.copy-vars :refer [new-var]])
   #?(:cljs [sci.impl.resolve])
   [clojure.set :as set]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [sci.ctx-store :as store]
   [sci.impl.callstack]
   [sci.impl.cljs]
   [sci.impl.core-protocols :as core-protocols]
   [sci.impl.deftype :as deftype]
   [sci.impl.destructure :as destructure]
   [sci.impl.doseq-macro :as doseq-macro]
   [sci.impl.fns :as fns]
   [sci.impl.for-macro :as for-macro]
   ;; no hierarchies on cljd, like the host
   #?@(:cljd [] :default [[sci.impl.hierarchies :as hierarchies]])
   [sci.impl.io :as io]
   [sci.impl.load :as load :refer [load-string load-reader]]
   [sci.impl.macroexpand :as mexpand]
   [sci.impl.macros :as macros]
   [sci.impl.multimethods :as mm]
   [sci.impl.parser :as parser]
   [sci.impl.protocols :as protocols]
   [sci.impl.read :as read :refer [read read-string]]
   [sci.impl.records :as records]
   [sci.impl.reify :as reify]
   [sci.impl.types :as types]
   [sci.impl.utils :as utils :refer [eval]]
   [sci.impl.vars :as vars]
   [sci.lang])
  #?(:cljs (:require-macros
            [sci.impl.copy-vars :refer [copy-var copy-core-var macrofy avoid-method-too-large]])))

#?(:cljd nil :clj (set! *warn-on-reflection* true))

(def clojure-core-ns sci.impl.utils/clojure-core-ns)

(defn merge
  "Returns a map that consists of the rest of the maps conj-ed onto
  the first.  If a key occurs in more than one map, the mapping from
  the latter (left-to-right) will be the mapping in the result."
  ([] nil)
  ([x] x)
  ([x y] (if (and x y) (into x y) (or x y)))
  ([x y & maps]
   (reduce merge (merge x y) maps)))

#?(:cljd nil
   :clj (defn -locking-impl [lockee lock-fn]
          (borkdude.graal.LockFix/lock lockee lock-fn)))

(defn locking* [_form _bindings
                #?(:cljd _x :clj x :cljs _x) & body]
  #?(:cljd `(do ~@body)
     :clj `(let [lockee# ~x]
             (clojure.core/-locking-impl lockee# (^{:once true} fn* [] ~@body)))
     :cljs `(do ~@body)))

(defn ->*
  [_ _ x & forms]
  (loop [x x, forms forms]
    (if forms
      (let [form (first forms)
            threaded (if (seq? form)
                       (with-meta `(~(first form) ~x ~@(next form)) (meta form))
                       (list form x))]
        (recur threaded (next forms)))
      x)))

(defn ->>*
  [_ _ x & forms]
  (loop [x x, forms forms]
    (if forms
      (let [form (first forms)
            threaded (if (seq? form)
                       (with-meta `(~(first form) ~@(next form)  ~x) (meta form))
                       (list form x))]
        (recur threaded (next forms)))
      x)))

(defn as->*
  [_ _ expr name & forms]
  `(let [~name ~expr
         ~@(interleave (repeat name) (butlast forms))]
     ~(if (empty? forms)
        name
        (last forms))))

(defn comment*
  [_ _ & _body])

(defn dotimes*
  [_ _ bindings & body]
  (assert (vector? bindings))
  (assert (= 2 (count bindings)))
  (let [i (first bindings)
        n (second bindings)]
    `(let [n# (long ~n)]
       (~sci.impl.utils/allowed-loop [~i 0]
        (when (< ~i n#)
          ~@body
          (~sci.impl.utils/allowed-recur (#?(:cljd ~'unchecked-inc :default unchecked-inc) ~i)))))))

(defn if-not*
  "if-not from clojure.core"
  ([&form &env test then] (if-not* &form &env test then nil))
  ([_&form _&env test then else]
   `(if (not ~test) ~then ~else)))

(defn when*
  [_ _ test & body]
  (list 'if test (cons 'do body)))

(defn when-not*
  "when-not from clojure.core"
  [_&form _&env test & body]
  (list 'if test nil (cons 'do body)))

(defn doto*
  "doto from clojure.core"
  [_&form _&env x & forms]
  (let [gx (gensym)]
    `(let [~gx ~x]
       ~@(map (fn [f]
                (with-meta
                  (if (seq? f)
                    `(~(first f) ~gx ~@(next f))
                    `(~f ~gx))
                  (meta f)))
              forms)
       ~gx)))

(defn cond*
  [_ _ & clauses]
  (when clauses
    (list 'if (first clauses)
          (if (next clauses)
            (second clauses)
            (throw (new #?(:cljd ArgumentError
                           :clj IllegalArgumentException
                           :cljs js/Error)
                        "cond requires an even number of forms")))
          (cons 'clojure.core/cond (next (next clauses))))))

(defn cond->*
  [_&form _&env expr & clauses]
  (assert (even? (count clauses)))
  (let [g (gensym)
        steps (map (fn [[test step]] `(if ~test (-> ~g ~step) ~g))
                   (partition 2 clauses))]
    `(let [~g ~expr
           ~@(interleave (repeat g) (butlast steps))]
       ~(if (empty? steps)
          g
          (last steps)))))

(defn cond->>*
  [_&form _&env expr & clauses]
  (assert (even? (count clauses)))
  (let [g (gensym)
        steps (map (fn [[test step]] `(if ~test (->> ~g ~step) ~g))
                   (partition 2 clauses))]
    `(let [~g ~expr
           ~@(interleave (repeat g) (butlast steps))]
       ~(if (empty? steps)
          g
          (last steps)))))

(defn- assert-single-binding-vector [expr macro-name bindings]
  (when-not (vector? bindings)
    (utils/throw-error-with-location (str macro-name " requires a vector for its binding") expr))
  (when-not (= 2 (count bindings))
    (utils/throw-error-with-location (str macro-name " requires exactly 2 forms in binding vector") expr)))

(defn if-let*
  ([&form &env bindings then]
   (if-let* &form &env bindings then nil))
  ([&form _&env bindings then else & _oldform]
   (assert-single-binding-vector &form "if-let" bindings)
   (let [form (bindings 0) tst (bindings 1)
         tmp (gensym "temp__")]
     `(let [~tmp ~tst]
        (if ~tmp
          ~(with-meta `(let [~form ~tmp]
                         ~then)
             (meta &form))
          ~else)))))

(defn if-some*
  ([&form &env bindings then]
   (if-some* &form &env bindings then nil))
  ([&form _&env bindings then else & _oldform]
   (assert-single-binding-vector &form "if-some" bindings)
   (let [form (bindings 0) tst (bindings 1)
         tmp (gensym "temp__")]
     `(let [~tmp ~tst]
        (if (nil? ~tmp)
          ~else
          ~(with-meta
             `(let [~form ~tmp]
                ~then)
             (meta &form)))))))

(defn when-let*
  [&form _&env bindings & body]
  (assert-single-binding-vector &form "when-let" bindings)
  (let [form (bindings 0) tst (bindings 1)
        tmp (gensym "temp__")]
    `(let [~tmp ~tst]
       (when ~tmp
         ~(with-meta
            `(let [~form ~tmp]
               ~@body)
            (meta &form))))))

(defn when-first* [_ _ bindings & body]
  (let [[x xs] bindings]
    `(when-let [xs# (seq ~xs)]
       (let [~x (first xs#)]
         ~@body))))

(defn when-some* [&form _ bindings & body]
  (assert-single-binding-vector &form "when-some" bindings)
  (let [form (bindings 0) tst (bindings 1)
        tmp (gensym "temp__")]
    `(let [~tmp ~tst]
       (if (nil? ~tmp)
         nil
         ~(with-meta
            `(let [~form ~tmp]
               ~@body)
            (meta &form))))))

(defn some->*
  [_&form _&env expr & forms]
  (let [g (gensym)
        steps (map (fn [step] `(if (nil? ~g) nil (-> ~g ~step)))
                   forms)]
    `(let [~g ~expr
           ~@(interleave (repeat g) (butlast steps))]
       ~(if (empty? steps)
          g
          (last steps)))))

(defn some->>*
  [_ _ expr & forms]
  (let [g (gensym)
        steps (map (fn [step] `(if (nil? ~g) nil (->> ~g ~step)))
                   forms)]
    `(let [~g ~expr
           ~@(interleave (repeat g) (butlast steps))]
       ~(if (empty? steps)
          g
          (last steps)))))

(defn declare*
  "defs the supplied var names with no bindings, useful for making forward declarations."
  [_ _ & names] `(do ~@(map #(list 'def (vary-meta % assoc :declared true)) names)))

(def ex-message
  #?(:cljd clojure.core/ex-message
     :default
     (if-let [v (resolve 'clojure.core/ex-message)]
       @v
       (fn ex-message [ex]
         (when (instance? #?(:clj Throwable :cljs js/Error) ex)
           #?(:clj (.getMessage ^Throwable ex)
              :cljs (.-message ex)))))))

(def ex-cause
  #?(:cljd clojure.core/ex-cause
     :default
     (if-let [v (resolve 'clojure.core/ex-cause)]
       @v
       (fn ex-message [ex]
         (when (instance? #?(:clj Throwable :cljs ExceptionInfo) ex)
           #?(:clj (.getCause ^Throwable ex)
              :cljs (.-cause ex)))))))

(def assert-var (sci.impl.utils/dynamic-var '*assert* true {:ns clojure-core-ns
                                                       :doc "When set to logical false, 'assert' will omit assertion checks in\n  compiled code. Defaults to true."}))

(defn assert*
  ([_&form _ x]
   (when @assert-var
     `(when-not ~x
        (throw (#?(:cljd ~'Exception. :clj AssertionError. :cljs js/Error.) (str "Assert failed: " (pr-str '~x)))))))
  ([_&form _ x message]
   (when @assert-var
     `(when-not ~x
        (throw (#?(:cljd ~'Exception. :clj AssertionError. :cljs js/Error.) (str "Assert failed: " ~message "\n" (pr-str '~x))))))))

(defn areduce* [_ _ a idx ret init expr]
  `(let [a# ~a l# (alength a#)]
     (loop  [~idx 0 ~ret ~init]
       (if (< ~idx l#)
         (recur (#?(:cljd ~'unchecked-inc :default unchecked-inc-int) ~idx) ~expr)
         ~ret))))

(defn amap* [_ _ a idx ret expr]
  `(let [a# ~a l# (alength a#)
         ~ret (aclone a#)]
     (loop  [~idx 0]
       (if (< ~idx  l#)
         (do
           (aset ~ret ~idx ~expr)
           (recur (#?(:cljd ~'unchecked-inc :default unchecked-inc) ~idx)))
         ~ret))))

(defn with-open*
  [_ _ bindings & body]
  (cond
    (= 0 (count bindings)) `(do ~@body)
    (symbol? (bindings 0)) `(let ~(subvec bindings 0 2)
                              (try
                                (with-open ~(subvec bindings 2) ~@body)
                                (finally
                                  (.close ~(bindings 0)))))
    :else #?(:cljd (throw (ArgumentError.
                          "with-open only allows Symbols in bindings"))
             :clj (throw (IllegalArgumentException.
                          "with-open only allows Symbols in bindings"))
             :cljs ::TODO)))

(defn letfn* [_ _ fnspecs & body]
  (let [syms (map first fnspecs)
        unique-syms (distinct syms)]
    `(let ~(vec (interleave syms (repeat '(clojure.core/-new-var))))
       ~@(map (fn [sym fn-spec]
                `(clojure.core/alter-var-root ~sym (constantly (fn ~sym ~@(rest fn-spec)))))
              syms fnspecs)
       (let ~(vec (interleave unique-syms (map (fn [sym]
                                                 `(clojure.core/var-get ~sym))
                                               unique-syms)))
         ~@body))))

(defn with-local-vars* [form _ name-vals-vec & body]
  (when-not (vector? name-vals-vec)
    (sci.impl.utils/throw-error-with-location "with-local-vars requires a vector for its bindings"
                                              form))
  (when-not (even? (count name-vals-vec))
    (sci.impl.utils/throw-error-with-location "with-local-vars requires an even number of forms in binding vector"
                                              form))
  `(let [~@(interleave (take-nth 2 name-vals-vec)
                       (repeat '(clojure.core/-new-dynamic-var)))]
     (clojure.core/push-thread-bindings (hash-map ~@name-vals-vec))
     (try
       ~@body
       (finally (clojure.core/pop-thread-bindings)))))

(defn vswap!
  "Non-atomically swaps the value of the volatile as if:
   (apply f current-value-of-vol args). Returns the value that
   was swapped in."
  [_ _ vol f & args]
  (let [v vol]
    `(vreset! ~v (~f (deref ~v) ~@args))))

(def memfn
  "Expands into code that creates a fn that expects to be passed an
  object and any args and calls the named instance method on the
  object passing the args. Use when you want to treat a JavaScript
  method as a first-class fn."
  ^:sci/macro (fn [_ _ name & args]
                (let [t (with-meta (gensym "target")
                          (meta name))]
                  `(fn [~t ~@args]
                     (. ~t (~name ~@args))))))

(defn delay*
  [_ _ & body]
  #?(:cljd `(clojure.core/-delay* (fn [] ~@body))
     :clj `(new clojure.lang.Delay (fn [] ~@body))
     :cljs `(new cljs.core/Delay (fn [] ~@body))))

(defn defn-*
  [_ _ name & decls]
  (list* `defn (with-meta name (assoc (meta name) :private true)) decls))

#?(:clj
   (defn import*
     [form _ & import-symbols-or-lists]
     (let [specs (map #(if (and (seq? %) (= 'quote (first %))) (second %) %)
                      import-symbols-or-lists)]
       (cons 'do
             (map #(with-meta (list 'clojure.core/import* %) (meta form))
                  (reduce (fn [v spec]
                            (if (symbol? spec)
                              (conj v (name spec))
                              (let [p (first spec) cs (rest spec)]
                                (into v (map #(str p "." %) cs)))))
                          [] specs))))))

(defn condp*
  [_ _ pred expr & clauses]
  (let [gpred (gensym "pred__")
        gexpr (gensym "expr__")
        emit (fn emit [pred expr args]
               (let [[[a b c :as clause] more]
                     (split-at (if (= :>> (second args)) 3 2) args)
                     n (count clause)]
                 (cond
                   (= 0 n) `(throw (new #?(:cljd ~'ArgumentError
                                           :clj IllegalArgumentException
                                           :cljs js/Error)
                                        (str "No matching clause: " ~expr)))
                   (= 1 n) a
                   (= 2 n) `(if (~pred ~a ~expr)
                              ~b
                              ~(emit pred expr more))
                   :else `(if-let [p# (~pred ~a ~expr)]
                            (~c p#)
                            ~(emit pred expr more)))))]
    `(let [~gpred ~pred
           ~gexpr ~expr]
       ~(emit gpred gexpr clauses))))

(defn defonce*
  [_ _ name expr]
  `(let [v# (def ~name)]
     (when-not (~'has-root-impl v#)
       (def ~name ~expr))))

(defn while*
  [_ _ test & body]
  `(loop []
     (when ~test
       ~@body
       (recur))))

(defn double-dot
  ([_ _ x form] `(. ~x ~form))
  ([_ _ x form & more] `(.. (. ~x ~form) ~@more)))

(defn lazy-cat* [_ _ & colls]
  `(concat ~@(map #(list `lazy-seq %) colls)))

(defn has-root-impl [sci-var]
  (sci.impl.vars/hasRoot sci-var))

;;;; Namespaces / vars

(defn sci-create-ns [ns-sym]
  (sci.impl.utils/namespace-object (:env (store/get-ctx)) ns-sym true nil))

(defn sci-find-ns* [ctx ns-sym]
  (when ns-sym
    (sci.impl.utils/namespace-object (:env ctx) ns-sym false nil)))

(defn sci-find-ns [ns-sym]
  (sci-find-ns* (store/get-ctx) ns-sym))

(defn sci-in-ns [ns-sym]
  (assert (symbol? ns-sym))
  #_(when-not (sci-find-ns ctx ns-sym)
      (sci-create-ns ctx ns-sym))
  (sci.impl.utils/set-namespace! (store/get-ctx) ns-sym {} false))

(defn sci-the-ns* [ctx x]
  (if (instance? #?(:cljd sci.lang/Namespace
                    :clj sci.lang.Namespace
                    :cljs sci.lang/Namespace) x) x
      (or (sci-find-ns* ctx x)
          (throw (new #?(:cljd Exception :clj Exception :cljs js/Error)
                      (str "No namespace: " x " found"))))))

(defn sci-the-ns [x]
  (let [ctx (store/get-ctx)]
    (sci-the-ns* ctx x)))

(defn sci-ns-name* [ctx ns]
  (let [#?@(:cljd [ns] :default [^sci.lang.Namespace ns]) (sci-the-ns* ctx ns)]
    (types/getName ns)))

(defn sci-ns-name [ns]
  (let [ctx (store/get-ctx)]
    (sci-ns-name* ctx ns)))

(defn sci-alias [alias-sym ns-sym]
  (let [ctx (store/get-ctx)
        ns-sym (if (symbol? ns-sym) ns-sym
                   (sci-ns-name* ctx ns-sym))]
    (swap! (:env ctx)
           (fn [env]
             (let [current-ns (sci.impl.utils/current-ns-name)]
               (assoc-in env [:namespaces current-ns :aliases alias-sym] ns-sym)))))
  nil)

(defn sci-ns-aliases* [ctx sci-ns]
  (let [name (sci-ns-name* ctx sci-ns)
        aliases (get-in @(:env ctx) [:namespaces name :aliases])]
    (zipmap (keys aliases)
            (map (fn [sym]
                   (or (sci.impl.utils/namespace-object (:env ctx) sym false nil)
                       (sci.lang/->Namespace sym nil)))
                 (vals aliases)))))

(defn sci-ns-aliases [sci-ns]
  (let [ctx (store/get-ctx)]
    (sci-ns-aliases* ctx sci-ns)))

(defn clean-ns [m]
  (dissoc m :aliases :imports :obj :refer :refers :types))

(defn- permitted-xf
  "Returns a transducer that keeps the ns map entries :allow and :deny in ctx permit.
  ns-name qualifies each key, or nil for keys written unqualified."
  [ctx ns-name]
  (filter (fn [[k v]]
            (utils/permitted? ctx (if ns-name (symbol (str ns-name) (str k)) k) v))))

(defn sci-ns-interns* [ctx sci-ns]
  (let [name (sci-ns-name* ctx sci-ns)
        m (get-in @(:env ctx) [:namespaces name])
        m (clean-ns m)]
    (cond->> m
      (:check-permissions ctx) (into {} (permitted-xf ctx name)))))

(defn sci-ns-interns [sci-ns]
  (let [ctx (store/get-ctx)]
    (sci-ns-interns* ctx sci-ns)))

(defn sci-ns-publics* [ctx sci-ns]
  (let [name (sci-ns-name* ctx sci-ns)
        m (get-in @(:env ctx) [:namespaces name])
        m (clean-ns m)]
    (into {} (cond-> (remove (fn [[_ v]] (:private (meta v))))
               (:check-permissions ctx) (comp (permitted-xf ctx name)))
          m)))

(defn sci-ns-publics [sci-ns]
  (let [ctx (store/get-ctx)]
    (sci-ns-publics* ctx sci-ns)))

(defn sci-ns-imports* [ctx sci-ns]
  (let [name (sci-ns-name* ctx sci-ns)
        env @(:env ctx)
        global-imports (:imports env)
        namespace-imports (get-in env [:namespaces name :imports])
        class-opts (:class->opts env)
        all-aliased (concat (keys global-imports) (keys namespace-imports))
        all-imports (concat (vals global-imports) (vals namespace-imports))]
    (zipmap all-aliased (map (comp :class #(get class-opts %)) all-imports))))

(defn sci-ns-imports [sci-ns]
  (let [ctx (store/get-ctx)]
    (sci-ns-imports* ctx sci-ns)))

(def ^:private core-refers-cache (volatile! nil))

(defn- core-refers
  "Returns the public vars of clojure-core, the clojure.core namespace map.
  Caches the result for the identical map."
  [clojure-core]
  (let [[cached-core cached-refers] @core-refers-cache]
    (if (identical? cached-core clojure-core)
      cached-refers
      (let [refers (into {} (remove (fn [[_ v]]
                                      (and (utils/var? v)
                                           (:private (meta v)))))
                         (clean-ns clojure-core))]
        (vreset! core-refers-cache [clojure-core refers])
        refers))))

(defn sci-ns-refers* [ctx sci-ns]
  (let [name (sci-ns-name* ctx sci-ns)
        env @(:env ctx)
        the-ns-map (get-in env [:namespaces name])
        refers (:refers the-ns-map)
        excluded (get-in the-ns-map [:refer 'clojure.core :exclude])
        core (core-refers (get-in env [:namespaces 'clojure.core]))]
    (cond->> (merge (if (seq excluded) (apply dissoc core excluded) core) refers)
      (:check-permissions ctx) (into {} (permitted-xf ctx nil)))))

(defn sci-ns-refers [sci-ns]
  (let [ctx (store/get-ctx)]
    (sci-ns-refers* ctx sci-ns)))

(defn sci-ns-types* [ctx sci-ns]
  (let [name (sci-ns-name* ctx sci-ns)]
    (get-in @(:env ctx) [:namespaces name :types])))

(defn sci-ns-map [sci-ns]
  (let [ctx (store/get-ctx)
        imports (sci-ns-imports* ctx sci-ns)]
    (merge (reduce-kv (fn [m k v] (if (contains? m k) m (assoc m k v)))
                      (sci-ns-refers* ctx sci-ns)
                      imports)
           (sci-ns-interns* ctx sci-ns)
           (sci-ns-types* ctx sci-ns))))

(defn sci-ns-unmap [sci-ns sym]
  (let [ctx (store/get-ctx)]
    (assert (symbol? sym)) ; protects :aliases, :imports, :obj, etc.
    (swap! (:env ctx)
           (fn [env]
             (let [name (sci-ns-name* ctx sci-ns)]
               (update-in env [:namespaces name]
                          (fn [the-ns-map]
                            (cond-> (cond (contains? (:refers the-ns-map) sym)
                                          (-> (update the-ns-map :refers dissoc sym)
                                              ;; remove lingering var that may have been
                                              ;; overwritten before, see #637
                                              (dissoc the-ns-map sym))
                                          (contains? the-ns-map sym)
                                          (dissoc the-ns-map sym)
                                          (or
                                           (contains? (:imports env) sym)
                                           (contains? (:imports the-ns-map) sym))
                                          ;; nil marks the imported class as unmapped
                                          (update the-ns-map :imports assoc sym nil)
                                          :else the-ns-map)
                              ;; keeps resolution from falling back to clojure.core
                              (and (not= 'clojure.core name)
                                   (contains? (core-refers (get-in env [:namespaces 'clojure.core])) sym))
                              (update-in [:refer 'clojure.core :exclude] (fnil conj #{}) sym))))))))
  nil)

(defn sci-ns-unalias [sci-ns sym]
  (let [ctx (store/get-ctx)]
    (swap! (:env ctx)
           (fn [env]
             (update-in env [:namespaces (sci-ns-name* ctx sci-ns) :aliases] dissoc sym)))
    nil))

(defn sci-all-ns []
  (let [env (:env (store/get-ctx))
        namespaces (get @env :namespaces)
        public (remove (fn [[_ v]]
                         (:private v)) namespaces)]
    (map #(sci.impl.utils/namespace-object env % true nil) (keys public))))

(defn sci-remove-ns [sym]
  (let [ctx (store/get-ctx)
        env (:env ctx)]
    (swap! env update :namespaces dissoc sym)
    nil))

(defn- check-intern-permission [ctx ns-name var-sym v]
  (when (and v
             (:check-permissions ctx)
             (not (utils/permitted? ctx (symbol (str ns-name) (str var-sym)) v)))
    (throw (ex-info (str var-sym " is not allowed!") {:type :sci/error}))))

(defn sci-intern
  ;; in this case the var will become unbound
  ([ns var-sym]
   (let [ctx (store/get-ctx)
         ns (sci-the-ns* ctx ns)
         ns-name (types/getName ns)
         env (:env ctx)]
     (or (when-let [v (get-in @env [:namespaces ns-name var-sym])]
           (check-intern-permission ctx ns-name var-sym v)
           v)
         (let [new-var (sci.impl.utils/new-var var-sym nil (assoc (meta var-sym) :ns ns))]
           (sci.impl.vars/unbind new-var)
           (swap! env assoc-in [:namespaces ns-name var-sym] new-var)
           new-var))))
  ([ns var-sym val]
   (let [ctx (store/get-ctx)
         ns (sci-the-ns* ctx ns)
         ns-name (types/getName ns)
         env (:env ctx)]
     (or (when-let [v (get-in @env [:namespaces ns-name var-sym])]
           (check-intern-permission ctx ns-name var-sym v)
           (sci.impl.vars/bindRoot v val)
           v)
         (let [new-var (sci.impl.utils/new-var var-sym val (assoc (meta var-sym) :ns ns))]
           (swap! env assoc-in [:namespaces ns-name var-sym] new-var)
           new-var)))))

(defn sci-bound?
  [sci-var]
  ;; see https://github.com/clojure/clojure/blob/cbb3fdf787a00d3c1443794b97ed7fe4bef8e888/src/jvm/clojure/lang/Var.java#L190
  (or (sci.impl.vars/hasRoot sci-var)
      (some? (sci.impl.vars/get-thread-binding sci-var))
      false))

;;;; End eval and read-string

;;;; Require + resolve

(defn require* [sci-ctx & args]
  (apply load/eval-require sci-ctx args))

(defn require [& args]
  (apply require* (store/get-ctx) args))

(defn use [& args]
  (apply load/eval-use (store/get-ctx) args))

#?(:cljs
   (do (defn refer-global* [_ _ & args]
         (let [args (map (fn [x]
                           (if (and (seq? x)
                                    (= 'quote (first x)))
                             (second x)
                             x))
                         args)]
           (apply load/eval-refer-global (store/get-ctx) args)))

       (defn require-global* [_ _ & args]
         (let [args (map (fn [x]
                           (if (and (seq? x)
                                    (= 'quote (first x)))
                             (second x)
                             x))
                         args)]
           (apply load/eval-require-global (store/get-ctx) args)))))

(defn sci-resolve*
  ([sci-ctx sym]
   (@sci.impl.utils/eval-resolve-state sci-ctx (:bindings sci-ctx) sym))
  ([sci-ctx env sym]
   (@sci.impl.utils/eval-resolve-state sci-ctx (:bindings sci-ctx) env sym)))

(defn sci-resolve
  ([sym] (sci-resolve* (store/get-ctx) sym))
  ([env sym] (sci-resolve* (store/get-ctx) env sym)))

(defn sci-refer [& args]
  (apply load/eval-refer (store/get-ctx) args))

(defn sci-refer-clojure [_ _ & filters]
  `(clojure.core/refer '~'clojure.core ~@filters))

(defn sci-ns-resolve
  ([ns sym]
   (let [ctx (store/get-ctx)]
     (sci.impl.vars/with-bindings {sci.impl.utils/current-ns (sci-the-ns* ctx ns)}
       (sci-resolve* ctx sym))))
  ([ns env sym]
   (let [ctx (store/get-ctx)]
     (sci.impl.vars/with-bindings {sci.impl.utils/current-ns (sci-the-ns* ctx ns)}
       (sci-resolve* ctx env sym)))))

(defn sci-requiring-resolve
  [sym]
  (let [sci-ctx (store/get-ctx)]
    (if (qualified-symbol? sym)
      (or (sci-resolve* sci-ctx sym)
          (let [namespace (-> sym namespace symbol)]
            (require* sci-ctx namespace)
            (sci-resolve* sci-ctx sym)))
      (throw (new #?(:cljd ArgumentError
                     :clj IllegalArgumentException
                     :cljs js/Error)
                  (str "Not a qualified symbol: " sym))))))

(defn sci-find-var [sym]
  (if (qualified-symbol? sym)
    (let [ctx (store/get-ctx)
          nsname (-> sym namespace symbol)
          sym' (-> sym name symbol)]
      (if-let [namespace (-> ctx :env deref :namespaces (get nsname))]
        (let [v (get namespace sym')]
          (when (or (not (:check-permissions ctx))
                    (utils/permitted? ctx sym v))
            v))
        (throw (new #?(:cljd ArgumentError
                       :clj IllegalArgumentException
                       :cljs js/Error)
                    (str "No such namespace: " nsname)))))
    (throw (new #?(:cljd ArgumentError
                   :clj IllegalArgumentException
                   :cljs js/Error)
                (str "Not a qualified symbol: " sym)))))

;;;; End require + resolve

;;;; Binding vars

(defn with-bindings*
  "Takes a map of Var/value pairs. Installs for the given Vars the associated
  values as thread-local bindings. Then calls f with the supplied arguments.
  Pops the installed bindings after f returned. Returns whatever f returns."
  [binding-map f & args]
  ;; important: outside try
  (sci.impl.vars/push-thread-bindings binding-map)
  (try
    (apply f args)
    (finally
      (sci.impl.vars/pop-thread-bindings))))

(defn sci-with-bindings
  [_ _ binding-map & body]
  `(clojure.core/with-bindings* ~binding-map (fn [] ~@body)))

(defn sci-binding
  [form _ bindings & body]
  (when-not (vector? bindings)
    (sci.impl.utils/throw-error-with-location "binding requires a vector for its bindings"
                                              form))
  (when-not (even? (count bindings))
    (sci.impl.utils/throw-error-with-location "binding requires an even number of forms in binding vector"
                                              form))
  (let [var-ize (fn [var-vals]
                  (loop [ret [] vvs (seq var-vals)]
                    (if vvs
                      (recur  (conj (conj ret `(var ~(first vvs))) (second vvs))
                              (next (next vvs)))
                      (seq ret))))]
    `(let []
       ;; important: outside try
       (clojure.core/push-thread-bindings (hash-map ~@(var-ize bindings)))
       (try
         ~@body
         (finally
           (clojure.core/pop-thread-bindings))))))

(defn bound-fn*
  "Returns a function, which will install the same bindings in effect as in
  the thread at the time bound-fn* was called and then call f with any given
  arguments. This may be used to define a helper function which runs on a
  different thread, but needs the same bindings in place."
  [f]
  (let [bindings (sci.impl.vars/get-thread-bindings)]
    (fn [& args]
      (apply with-bindings* bindings f args))))

(defn sci-bound-fn
  "Returns a function defined by the given fntail, which will install the
  same bindings in effect as in the thread at the time bound-fn was called.
  This may be used to define a helper function which runs on a different
  thread, but needs the same bindings in place."
  [_ _ & fntail]
  `(clojure.core/bound-fn* (fn ~@fntail)))

(defn sci-thread-bound? [& vars]
  (every? #(sci.impl.vars/get-thread-binding %) vars))

(defn sci-with-redefs-fn
  [binding-map func]
  (let [root-bind (fn [m]
                    (doseq [[a-var a-val] m]
                      (sci.impl.vars/bindRoot a-var a-val)))
        old-vals (zipmap (keys binding-map)
                         (map #(sci.impl.vars/getRawRoot %) (keys binding-map)))]
    (try
      (root-bind binding-map)
      (func)
      (finally
        (root-bind old-vals)))))

(defn sci-with-redefs
  [_ _ bindings & body]
  `(clojure.core/with-redefs-fn
     ~(zipmap (map #(list `var %) (take-nth 2 bindings))
              (take-nth 2 (next bindings)))
     (fn [] ~@body)))

;;;; End binding vars

;;;; Patch for symbol to make it work with sci vars

(defn symbol*
  "Returns a Symbol with the given namespace and name. Arity-1 works
  on strings, keywords, and vars."
  ([name]
   ;; (prn :name name (type name))
   (if (sci.impl.utils/var? name) (let [m (meta name)
                                        ns (:ns m)
                                        nm (:name m)]
                                    (when (and ns nm)
                                      (symbol (str (types/getName ns))
                                              (str (clojure.core/name nm)))))
       (symbol name)))
  ([ns name] (symbol ns name)))

;;;;

;;;; Macroexpand

(defn macroexpand*
  ([expr]
   (mexpand/macroexpand (store/get-ctx) expr))
  ([env expr]
   (mexpand/macroexpand (cond-> (store/get-ctx)
                          env (update :bindings merge env))
                        expr)))

(defn macroexpand-1*
  ([expr]
   (mexpand/macroexpand-1 (store/get-ctx) expr))
  ([env expr]
   (mexpand/macroexpand-1 (cond-> (store/get-ctx)
                            env (update :bindings merge env))
                          expr)))

;;;;

#?(:clj
   (def clojure-lang
     {:private true
      :obj (sci.lang/->Namespace 'clojure.lang nil)
      ;; IDeref as protocol instead of class
      'IDeref core-protocols/deref-protocol
      'deref core-protocols/deref
      'IBlockingDeref core-protocols/blocking-deref-protocol
      ;; IAtom as protocol instead of class
      'IAtom core-protocols/swap-protocol
      'swap core-protocols/swap
      'reset core-protocols/reset
      'compareAndSet core-protocols/compareAndSet
      'IAtom2 core-protocols/iatom2-protocol
      'resetVals core-protocols/resetVals
      'swapVals core-protocols/swapVals
      'IRef core-protocols/iref-protocol
      'addWatch core-protocols/addWatch
      'removeWatch core-protocols/removeWatch
      'getWatches core-protocols/getWatches
      'setValidator core-protocols/setValidator
      'getValidator core-protocols/getValidator
      'IFn core-protocols/ifn-protocol
      'invoke (new-var 'invoke types/sci-invoke)
      'applyTo (new-var 'applyTo types/sci-apply-to)}))

;;;; Record impl

(defn -create-type [data]
  (let [ctx (store/get-ctx)
        env (:env ctx)
        cnn (sci.impl.utils/current-ns-name)
        type-name (symbol (let [s (clojure.core/str (:sci.impl/type-name data))
                                i (str/last-index-of s ".")]
                            (if i (subs s (inc i)) s)))
        ;; adopt the Type that analyze-deftype* registered at analysis time:
        ;; analyzed method bodies and factories reference that object, so
        ;; creating a fresh one here would make (instance? Foo x) and native
        ;; protocol installs miss
        existing (let [t (get-in @env [:namespaces cnn :types type-name])]
                   (when (and (sci.impl.utils/sci-type? t)
                              (= (:sci.impl/type-name (types/getVal t))
                                 (:sci.impl/type-name data)))
                     t))
        data (if existing
               (merge (types/getVal existing) data)
               data)
        ;; on CLJS every sci deftype and defrecord gets its own JS prototype
        ;; so that native protocols can be implemented/extended per type (see
        ;; sci.impl.deftype/-install-native-protocol!)
        data #?(:cljs (if (:sci.impl/js-prototype data)
                        data
                        (assoc data :sci.impl/js-prototype
                               (sci.impl.deftype/new-js-prototype
                                (if (:sci.impl/record data)
                                  sci.impl.records/SciRecord
                                  sci.impl.deftype/SciType))))
                :default data)
        ;; fields become JS accessors on the prototype so host-style
        ;; interop ((.-field x), set!) matches compiled CLJS semantics
        _ #?(:cljs (when-let [fields (:sci.impl/fields data)]
                     (sci.impl.deftype/-install-field-accessors!
                      (:sci.impl/js-prototype data) fields
                      (boolean (:sci.impl/record data))))
             :default nil)
        t (if existing
            (do (types/setVal existing data)
                existing)
            (sci.lang/->Type data))]
    (swap! env (fn [env]
                 (-> env
                     (update-in [:namespaces cnn :types] assoc type-name t)
                     ;; Remove any var that might have been created by (declare)
                     (update-in [:namespaces cnn] dissoc type-name))))
    t))

(def sci-impl-records
  {:obj (sci.lang/->Namespace 'sci.impl.records nil)
   :private true
   'toString sci.impl.records/to-string
   '-create-record-type -create-type
   '->record-impl sci.impl.records/->record-impl})

(def sci-impl-deftype
  {:obj (sci.lang/->Namespace 'sci.impl.deftype nil)
   :private true
   'toString sci.impl.deftype/to-string
   #?@(:clj ['equals sci.impl.deftype/equals
             'hashCode sci.impl.deftype/hashCode])
   '-create-type -create-type
   '->type-impl sci.impl.deftype/->type-impl
   '-inner-impl sci.impl.types/getVal
   '-mutate sci.impl.types/-mutate
   #?@(:cljs ['-install-native-protocol! sci.impl.deftype/-install-native-protocol!])
   'type types/type-impl})

#?(:clj
   (mm/register-internal-multi-fns!
    {core-protocols/deref :clojure.lang/deref
     core-protocols/swap :clojure.lang/swap
     core-protocols/reset :clojure.lang/reset
     core-protocols/compareAndSet :clojure.lang/compareAndSet
     core-protocols/swapVals :clojure.lang/swapVals
     core-protocols/resetVals :clojure.lang/resetVals
     core-protocols/addWatch :clojure.lang/addWatch
     core-protocols/removeWatch :clojure.lang/removeWatch
     core-protocols/getWatches :clojure.lang/getWatches
     core-protocols/setValidator :clojure.lang/setValidator
     core-protocols/getValidator :clojure.lang/getValidator
     core-protocols/inst-ms* :clojure.core/inst-ms*
     types/sci-invoke :clojure.lang/invoke
     types/sci-apply-to :clojure.lang/applyTo
     sci.impl.deftype/to-string :sci.impl.deftype/toString
     sci.impl.deftype/equals :sci.impl.deftype/equals
     sci.impl.deftype/hashCode :sci.impl.deftype/hashCode
     sci.impl.records/to-string :sci.impl.records/toString}))

(def sci-impl-protocols
  {:obj (sci.lang/->Namespace 'sci.impl.protocols nil)
   :private true
   #?@(:cljs ['-extend-native! sci.impl.protocols/-extend-native!])
   'type->str sci.impl.protocols/type->str
   '-extend-satisfies! sci.impl.protocols/-extend-satisfies!})

;;;; REPL vars

;; nil init: the bare sym would reference the var being defined itself

(def *1 (copy-var *1 clojure-core-ns {:copy-meta-from clojure.core/*1 :init nil}))

(def *2 (copy-var *2 clojure-core-ns {:copy-meta-from clojure.core/*2 :init nil}))

(def *3 (copy-var *3 clojure-core-ns {:copy-meta-from clojure.core/*3 :init nil}))

(def *e (copy-var *e clojure-core-ns {:copy-meta-from clojure.core/*e :init nil}))

;;;; Patch for CLJS type

#?(:cljs
   (defn type [x]
     (or (get (meta x) :type)
         (cljs.core/type x))))

#?(:cljs
   (defn array-list* []
     (let [items (cljs.core/array-list)
           add (.-add items)
           size (.-size items)
           clear (.-clear items)
           is-empty (.-isEmpty items)
           to-array (.-toArray items)]
       ;; SCI resolves interop members by their source names at runtime, while
       ;; Closure may rename ArrayList's prototype methods under :advanced.
       ;; Capture the compiled slots and publish stable aliases on the instance.
       (aset items "add" add)
       (aset items "size" size)
       (aset items "clear" clear)
       (aset items "isEmpty" is-empty)
       (aset items "toArray" to-array)
       items)))

;;;; Clojure 1.11.0 kwargs

#?(:cljs
   (sci.impl.cljs/when-not-var-exists seq-to-map-for-destructuring
                                      (defn seq-to-map-for-destructuring
                                        "Builds a map from a seq as described in
  https://clojure.org/reference/special_forms#keyword-arguments"
                                        [s]
                                        (if (next s)
                                          (.createAsIfByAssoc PersistentArrayMap (to-array s))
                                          (if (seq s) (first s) (.-EMPTY PersistentArrayMap))))))

;;;; Clojure 1.13 destructuring

(def ^:private req-not-found #?(:cljd ^:unique (Object.)
                                :clj (Object.)
                                :cljs (js/Object.)))

(defn req!
  "Like arity-2 'get', but throws if key not present."
  [m k]
  (let [v (get m k req-not-found)]
    (if (identical? v req-not-found)
      (throw (new #?(:cljd ArgumentError
                     :clj IllegalArgumentException
                     :cljs js/Error)
                  (str "Missing required key: " (if (string? k) (pr-str k) k))))
      v)))

(defn some-vals
  "Returns a map with only the non-nil values of map m. Returns nil if
  m has no non-nil vals."
  [m]
  (when m
    (reduce-kv
     (fn [m k v] (if (some? v) (assoc m k v) m))
     nil m)))

(defn selector
  "Builds a selecting-fn from m, a map destructuring form that must
  include one or more of the :select, :all, :missing, and :excess
  directives. The return function takes a collection, destructures it
  per m, and returns a map of the result(s).

  If m has exactly one directive, the result is the value that
  directive would yield. If m has more than one directive, then it
  returns a map of directives to values.

  As in destructuring, :missing controls whether missing required keys
  throw or are collected.

  While a map destructuring form may and sometimes must include
  bindings, selector doesn't produce bindings, thus ignoring the
  associated directive names.

  Throws an exception if the argument is not a map."
  {:arglists '([m])}
  [_ _ m]
  (when (not (map? m))
    (throw (new #?(:cljd ArgumentError
                   :clj IllegalArgumentException
                   :cljs js/Error)
                "expected a map")))
  (let [dirs [:select :excess :missing :all]
        names (zipmap (filter m dirs) (repeatedly gensym))
        gmap (gensym "map__")]
    (if (empty? names)
      (throw (new #?(:cljd ArgumentError
                     :clj IllegalArgumentException
                     :cljs js/Error)
                  "form must contain at least one of :select :excess :missing :all"))
      (list 'clojure.core/fn (gensym "selector")
            [gmap]
            (list 'clojure.core/let [(merge m names) gmap]
                  (if (= 1 (count names))
                    (-> names first val)
                    (list 'clojure.core/some-vals names)))))))

#?(:clj (def clojure-version-var
          (sci.impl.utils/dynamic-var
           '*clojure-version* (update clojure.core/*clojure-version*
                                      :qualifier (fn [qualifier]
                                                   (if qualifier
                                                     (str qualifier "-SCI")
                                                     "SCI")))
           {:ns clojure-core-ns
            :doc "The version info for Clojure core, as a map containing :major :minor \n  :incremental and :qualifier keys. Feature releases may increment \n  :minor and/or :major, bugfix releases will increment :incremental. \n  Possible values of :qualifier include \"GA\", \"SNAPSHOT\", \"RC-x\" \"BETA-x\""})))

#?(:clj (defn
          clojure-version
          "Returns clojure version as a printable string."
          []
          (let [*clojure-version* @clojure-version-var]
            (str (:major *clojure-version*)
                 "."
                 (:minor *clojure-version*)
                 (when-let [i (:incremental *clojure-version*)]
                   (str "." i))
                 (when-let [q (:qualifier *clojure-version*)]
                   (when (pos? (count q)) (str "-" q)))
                 (when (:interim *clojure-version*)
                   "-SNAPSHOT")))))

#?(:cljd nil
   :clj
   (defmulti print-method (fn [x _w] (type x))
     :hierarchy
     (reify clojure.lang.IRef
       (deref [_] (throw (java.lang.SecurityException.
                          "Print-method is not allowed by default since it mutates the global runtime. Add it to SCI ctx via {:namespaces {'clojure.core print-method}}"))))))

#?(:cljd nil
   :clj
   (defmulti print-dup (fn [x _w] (class x))
     :hierarchy
     (reify clojure.lang.IRef
       (deref [_] (throw (java.lang.SecurityException.
                          "Print-dup is not allowed by default since it mutates the global runtime. Add it to SCI ctx via {:namespaces {'clojure.core print-dup}}"))))))

#?(:cljs
   (defn alter-meta!
     "Atomically sets the metadata for a namespace/var/ref/agent/atom to be:

  (apply f its-current-meta args)

  f must be free of side-effects"
     [iref f & args]
     (if (utils/sci-type? iref)
       (types/setVal iref (apply f (types/getVal iref) args))
       (let [m (meta iref)]
         (if-not (:sci/built-in m)
           (apply cljs.core/alter-meta! iref f args)
           (throw (ex-info (str "Built-in var " iref " is read-only.")
                           {:var iref})))))))

(defn- let** [expr _ bindings & body]
  (when-not (vector? bindings)
    (utils/throw-error-with-location "let requires a vector for its binding" expr))
  (when-not (even? (count bindings))
    (utils/throw-error-with-location "let requires an even number of forms in binding vector" expr))
  `(let* ~(destructure/destructure bindings (meta expr))
     ~@body))

(defn loop**
  [expr _ bindings & body]
  (when-not (vector? bindings)
    (utils/throw-error-with-location "let requires a vector for its binding" expr))
  (when-not (even? (count bindings))
    (utils/throw-error-with-location "let requires an even number of forms in binding vector" expr))
  (let [db (if (every? symbol? bindings)
             bindings
             (destructure/destructure bindings))]
    (if (identical? db bindings)
      `(loop* ~bindings ~@body)
      (let [vs (take-nth 2 (drop 1 bindings))
            bs (take-nth 2 bindings)
            gs (map (fn [b] (if (symbol? b) b (gensym))) bs)
            bfs (reduce (fn [ret [b v g]]
                          (if (symbol? b)
                            (conj ret g v)
                            (conj ret g v b g)))
                        [] (map vector bs vs gs))]
        `(let ~bfs
           (loop* ~(vec (interleave gs gs))
                  (let ~(vec (interleave bs gs))
                    ~@body)))))))

(defn or*
  "This is a macro for compatiblity. Only there for docs and macroexpand, faster impl in analyzer.cljc"
  ([_ _] nil)
  ([_ _ x] x)
  ([_ _ x & next]
   `(let [or# ~x]
      (if or# or# (or ~@next)))))

(defn and*
  "This is a macro for compatiblity. Only there for docs and macroexpand, faster impl in analyzer.cljc"
  ([_ _] true)
  ([_ _ x] x)
  ([_ _ x & next]
   `(let [and# ~x]
      (if and# (and ~@next) and#))))

(defn case**
  [_ _ e & clauses]
  (let [ge (gensym)
        ex-class #?(:cljd 'ArgumentError :clj 'java.lang.IllegalArgumentException :cljs 'js/Error)
        default (if (odd? (count clauses))
                  (last clauses)
                  `(throw (new ~ex-class (str "No matching clause: " ~ge))))
        clauses (if (odd? (count clauses)) (butlast clauses) clauses)
        pairs (partition 2 clauses)
        expanded (mapcat (fn [[test expr]]
                           (if (seq? test)
                             (map (fn [t] [t expr]) test)
                             [[test expr]]))
                         pairs)
        imap (loop [expanded (seq expanded)
                    imap {}
                    seen #{}
                    i 0]
               (if expanded
                 (let [[test expr] (first expanded)]
                   (when (contains? seen test)
                     (throw (#?(:cljd ArgumentError. :clj IllegalArgumentException. :cljs js/Error.)
                             (str "Duplicate case test constant: " test))))
                   (recur (next expanded)
                          (assoc imap i [test expr])
                          (conj seen test)
                          (inc i)))
                 imap))]
    `(let* [~ge ~e] (case* ~ge 0 0 ~default ~imap :sparse :hash-equiv nil))))

(defn loaded-libs** [syms]
  (utils/dynamic-var
   '*loaded-libs* (#?(:cljd atom :clj ref :cljs atom)
                   (into #?(:cljd (sorted-set-by (fn [a b] (compare (str a) (str b))))
                            :default (sorted-set))
                         syms))
   {:doc "A ref to a sorted set of symbols representing loaded libs"
    :ns clojure-core-ns
    :private true
    :sci/built-in true}))

(defn loaded-libs* []
  (-> (store/get-ctx) :env deref :namespaces
      (get 'clojure.core)
      (get '*loaded-libs*)
      deref deref))

(defn -add-loaded-lib [name]
  (load/add-loaded-lib @(:env (store/get-ctx)) name)
  nil)

(defn ns*
  [_form _ name & references]
  (let [process-reference
        (fn [[kname & args :as expr]]
          (with-meta `(~(symbol "clojure.core" (clojure.core/name kname))
                       ~@(map #(list 'quote %) args))
            (meta expr)))
        docstring  (when (string? (first references)) (first references))
        references (if docstring (next references) references)
        name (if docstring
               (vary-meta name assoc :doc docstring)
               name)
        metadata   (when (map? (first references)) (first references))
        references (if metadata (next references) references)
        name (if metadata
               (vary-meta name merge metadata)
               name)
        #_#_gen-class-clause (first (filter #(= :gen-class (first %)) references))
        #_#_gen-class-call
        (when gen-class-clause
          (list* `gen-class :name (.replace (str name) \- \_) :impl-ns name :main true (next gen-class-clause)))
        references (remove #(= :gen-class (first %)) references)
                                        ;ns-effect (clojure.core/in-ns name)
        name-metadata (meta name)
        exp `(do
               (clojure.core/in-ns '~name)
               ~@(when name-metadata
                   `(clojure.core/alter-meta! (~'find-ns '~name) (constantly  ~name-metadata)))
               #_~@(when gen-class-call (list gen-class-call))
               #_~@(when (and (not= name 'clojure.core) (not-any? #(= :refer-clojure (first %)) references))
                     `((clojure.core/refer '~'clojure.core)))
               ~@(map process-reference references)
               (if (= '~name 'clojure.core)
                 nil
                 (do (clojure.core/-add-loaded-lib '~name) nil)))]
    ;;(println exp)
    exp))

(defn lazy-seq*
  [_ _ & body]
  #?(:cljd `(clojure.core/-lazy-seq* (fn [] ~@body))
     :clj  (list 'new 'clojure.lang.LazySeq (list* '^{:once true} fn* [] body))
     :cljs `(new cljs.core/LazySeq nil (fn [] ~@body) nil nil)))

(defn time
  "Evaluates expr and prints the time it took. Returns the value of expr."
  [_ _ expr]
  `(let [start# (clojure.core/system-time)
         ret# ~expr]
     (prn (str "Elapsed time: "
               #?(:cljd (/ (double (- (clojure.core/system-time) start#)) 1000.0)
                  :clj (/ (double (- (clojure.core/system-time) start#)) 1000000.0)
                  :cljs (.toFixed (- (clojure.core/system-time) start#) 6))
               " msecs"))
     ret#))

#?(:cljs
   (defn exists?
     "Return true if argument exists, analogous to usage of typeof operator
   in JavaScript."
     [_ _&env x]
     (let [ctx (store/get-ctx)]
       (if (symbol? x)
         (if (qualified-symbol? x)
           (if (= "js" (namespace x))
             (let [splits (str/split (name x) ".")]
               (list* 'cljs.core/and
                      (map (fn [accessor]
                             (list 'cljs.core/not (list 'cljs.core/undefined? (symbol "js" (str accessor)))))
                           (reduce (fn [acc split]
                                     (let [new-sym (let [la (last acc)]
                                                     (str la (when la ".") split))]
                                       (conj acc new-sym)))
                                   [] splits))))
             (boolean (try (sci.impl.resolve/resolve-symbol ctx x nil nil)
                           (catch :default _ nil))))
           (or (boolean (sci-find-ns* ctx x))
               (boolean (try (sci.impl.resolve/resolve-symbol ctx x nil nil)
                             (catch :default _ nil)))))
         `(some? ~x)))))

#?(:cljd (defn system-time []
          (.-microsecondsSinceEpoch (DateTime/now)))
          :clj (defn system-time []
          (System/nanoTime)))

#?(:clj
   (do
     (set! *warn-on-reflection* false)
     (defn reflective-aset [arr idx val]
       (clojure.lang.RT/aset arr idx val))
     (set! *warn-on-reflection* true)))

(+ 1 2 3)

#?(:clj (defn aset*
          "Sets the value at the index/indices. Works on Java arrays of
           reference types. Returns val."
          ([arr idx val]
           (let [ctype (.getComponentType (class arr))]
             (if (.isPrimitive ctype)
               ;; dispatch to the typed RT/aset overloads: calling the
               ;; overloaded RT/aset with Object arguments reflects on every
               ;; write, which costs microseconds
               (let [i (int idx)]
                 (condp identical? ctype
                   Double/TYPE    (clojure.lang.RT/aset ^doubles arr i (double val))
                   Long/TYPE      (clojure.lang.RT/aset ^longs arr i (long val))
                   Integer/TYPE   (clojure.lang.RT/aset ^ints arr i (int val))
                   Boolean/TYPE   (clojure.lang.RT/aset ^booleans arr i (boolean val))
                   Byte/TYPE      (clojure.lang.RT/aset ^bytes arr i (byte val))
                   Character/TYPE (clojure.lang.RT/aset ^chars arr i (char val))
                   Float/TYPE     (clojure.lang.RT/aset ^floats arr i (float val))
                   Short/TYPE     (clojure.lang.RT/aset ^shorts arr i (short val))
                   (reflective-aset arr idx val)))
               (aset ^objects arr idx val))))
          ([arr idx idx2 & idxv]
           (apply aset* (aget ^objects arr idx) idx2 idxv))))

#?(:cljd nil :clj (def ^:private doubles-class (Class/forName "[D")))
#?(:cljd nil :clj (def ^:private ints-class (Class/forName "[I")))
#?(:cljd nil :clj (def ^:private longs-class (Class/forName "[J")))
#?(:cljd nil :clj (def ^:private floats-class (Class/forName "[F")))
#?(:cljd nil :clj (def ^:private bytes-class (Class/forName "[B")))
#?(:cljd nil :clj (def ^:private chars-class (Class/forName "[C")))
#?(:cljd nil :clj (def ^:private shorts-class (Class/forName "[S")))
#?(:cljd nil :clj (def ^:private booleans-class (Class/forName "[Z")))
#?(:cljd nil :clj (def ^:private ^Class objects-class (Class/forName "[Ljava.lang.Object;")))

#?(:cljd nil :clj (def ^:private generic-aget aget))

#?(:cljd nil :clj (defn aget*
          "Returns the value at the index/indices. Works on Java arrays of all
           types."
          ([arr idx]
           (let [long? (instance? Long idx)]
             (if (or long? (instance? Integer idx))
               (let [i (if long?
                         (clojure.lang.RT/intCast (.longValue ^Long idx))
                         (.intValue ^Integer idx))
                     c (class arr)]
                 (cond (identical? c doubles-class) (aget ^doubles arr i)
                       (identical? c ints-class) (aget ^ints arr i)
                       (identical? c longs-class) (aget ^longs arr i)
                       (.isInstance objects-class arr) (aget ^objects arr i)
                       (identical? c bytes-class) (aget ^bytes arr i)
                       (identical? c chars-class) (aget ^chars arr i)
                       (identical? c floats-class) (aget ^floats arr i)
                       (identical? c shorts-class) (aget ^shorts arr i)
                       (identical? c booleans-class) (aget ^booleans arr i)
                       :else (generic-aget arr idx)))
               (generic-aget arr idx))))
          ([arr idx & idxs]
           (apply aget* (aget* arr idx) idxs))))

#?(:cljs (defn js-in [k obj]
           (js/Reflect.has obj k)))

#?(:cljs (defn this-as [_form _env name & body]
           `(let [~name ~fns/this-as-sentinel]
              ~@body)))

;; Promise helpers for async/await transformation (CLJS only)
;; These provide efficient interop as inlined functions
#?(:cljs
   (do
     (defn promise-resolve
       "Wrap value in a resolved promise. Used by async transformer."
       [v]
       (js/Promise.resolve v))

     (defn promise-then
       "Chain a callback on a promise. Used by async transformer."
       [p f]
       (.then p f))

     (defn promise-catch
       "Add error handler to a promise. Used by async transformer."
       [p f]
       (.catch p f))

     (defn promise-catch-for-try
       "Add error handler that unwraps SCI error wrapping before calling handler.
        SCI's interpreter wraps exceptions with {:type :sci/error} for location tracking,
        but async catch handlers need the original exception (like sync eval-try uses ex-cause)."
       [p f]
       (.catch p (fn [e]
                   (f (if (= :sci/error (:type (ex-data e)))
                        (or (ex-cause e) e)
                        e)))))

     (defn promise-finally
       "Add finally handler to a promise. Used by async transformer."
       [p f]
       (.finally p f))

     (def async-await-namespace (sci.lang/->Namespace 'sci.impl.async-await nil))))

(defn eval* [form]
  (let [ctx (store/get-ctx)]
    (eval ctx form)))

(macros/usetime

 (def clojure-core
   (merge
   (avoid-method-too-large
    {:obj clojure-core-ns
     '*ns* sci.impl.utils/current-ns
     ;; io
     '*in* sci.impl.io/in
     '*out* sci.impl.io/out
     '*err* sci.impl.io/err
     '*file* sci.impl.utils/current-file
     '*flush-on-newline* sci.impl.io/flush-on-newline
     #?@(:cljs ['*print-fn* sci.impl.io/print-fn
                '*print-err-fn* sci.impl.io/print-err-fn])
     '*print-length* sci.impl.io/print-length
     '*print-level* sci.impl.io/print-level
     '*print-meta* sci.impl.io/print-meta
     '*print-namespace-maps* sci.impl.io/print-namespace-maps
     '*print-readably* sci.impl.io/print-readably
     '*print-dup* sci.impl.io/print-dup-var
     #?@(:cljs ['*print-newline* sci.impl.io/print-newline])
     'newline (copy-var sci.impl.io/newline clojure-core-ns {:name 'newline})
     'flush (copy-core-var sci.impl.io/flush)
     'pr (copy-var sci.impl.io/pr clojure-core-ns {:name 'pr})
     #?@(:clj ['pr-on (new-var 'pr-on sci.impl.io/core-pr-on clojure-core-ns {:private true})])
     'prn (copy-core-var sci.impl.io/prn)
     'print (copy-core-var sci.impl.io/print)
     'println (copy-core-var sci.impl.io/println)
     'println-str (copy-core-var sci.impl.io/println-str)
     'pr-str (copy-core-var sci.impl.io/pr-str)
     'prn-str (copy-core-var sci.impl.io/prn-str)
     'print-str (copy-core-var #?(:cljd sci.impl.io/print-str :cljs sci.impl.io/print-str :clj print-str))
     #?@(:clj ['print-method (copy-core-var print-method)])
     #?@(:clj ['print-dup (copy-core-var print-dup)])
     #?@(:clj ['printf (copy-core-var sci.impl.io/printf)])
     #?@(:clj ['print-simple (copy-core-var sci.impl.io/print-simple)])
     'with-out-str (macrofy 'with-out-str sci.impl.io/with-out-str)
     #?@(:clj ['with-in-str (macrofy 'with-in-str sci.impl.io/with-in-str)
               'read-line (copy-core-var sci.impl.io/read-line)])
     ;; end io
     ;; read
     '*data-readers* parser/data-readers
     '*default-data-reader-fn* parser/default-data-reader-fn
     '*read-eval* parser/read-eval
     '*reader-resolver* parser/reader-resolver
     '*suppress-read* parser/suppress-read
     'read (copy-var read clojure-core-ns {:copy-meta-from 'clojure.core/read})
     'read-string (copy-var read-string clojure-core-ns {:copy-meta-from 'clojure.core/read-string})
     #?@(:clj ['reader-conditional (copy-core-var reader-conditional)])
     #?@(:clj ['reader-conditional? (copy-core-var reader-conditional?)])
     ;; end read
     ;; REPL variables
     '*1 *1
     '*2 *2
     '*3 *3
     '*e *e
     ;; end REPL variables
     ;; clojure dynamic vars
     #?@(:clj ['*clojure-version* clojure-version-var
               #?@(:cljd [] :default ['clojure-version (copy-core-var clojure-version)])
               '*warn-on-reflection* utils/warn-on-reflection-var
               '*unchecked-math* utils/unchecked-math-var])
     ;; end clojure dynamic vars
     ;; multimethods
     'defmulti (macrofy 'defmulti sci.impl.multimethods/defmulti clojure-core-ns)
     'defmethod (macrofy 'defmethod sci.impl.multimethods/defmethod)
     #?@(:cljd ['get-method (new-var 'get-method sci.impl.multimethods/get-method-impl clojure-core-ns)]
         :clj ['get-method (copy-var sci.impl.multimethods/get-method-impl clojure-core-ns {:copy-meta-from 'clojure.core/get-method})]
         :default ['get-method (copy-core-var get-method)])
     #?@(:cljd ['methods (new-var 'methods sci.impl.multimethods/methods-impl clojure-core-ns)]
         :clj ['methods (copy-var sci.impl.multimethods/methods-impl clojure-core-ns {:copy-meta-from 'clojure.core/methods})]
         :default ['methods (copy-core-var methods)])
     'multi-fn-add-method-impl (copy-var sci.impl.multimethods/multi-fn-add-method-impl clojure-core-ns)
     'multi-fn?-impl (copy-var sci.impl.multimethods/multi-fn?-impl clojure-core-ns)
     'multi-fn-impl (copy-var sci.impl.multimethods/multi-fn-impl clojure-core-ns)
     #?@(:cljd []
         :clj ['prefer-method (copy-var sci.impl.multimethods/prefer-method-impl clojure-core-ns {:copy-meta-from 'clojure.core/prefer-method})]
         :default ['prefer-method (copy-core-var prefer-method)])
     #?@(:cljd []
         :clj ['prefers (copy-var sci.impl.multimethods/prefers-impl clojure-core-ns {:copy-meta-from 'clojure.core/prefers})]
         :default ['prefers (copy-core-var prefers)])
     #?@(:cljd ['remove-method (new-var 'remove-method sci.impl.multimethods/remove-method-impl clojure-core-ns)]
         :clj ['remove-method (copy-var sci.impl.multimethods/remove-method-impl clojure-core-ns {:copy-meta-from 'clojure.core/remove-method})]
         :default ['remove-method (copy-core-var remove-method)])
     #?@(:cljd []
         :clj ['remove-all-methods (copy-var sci.impl.multimethods/remove-all-methods-impl clojure-core-ns {:copy-meta-from 'clojure.core/remove-all-methods})]
         :default ['remove-all-methods (copy-core-var remove-all-methods)])
     ;; end multimethods
     ;; protocols
     'defprotocol (macrofy 'defprotocol sci.impl.protocols/defprotocol
                           clojure-core-ns)
     'extend (copy-var sci.impl.protocols/extend clojure-core-ns {:name 'extend})
     'extends? (copy-core-var sci.impl.protocols/extends?)
     'extend-type (macrofy 'extend-type sci.impl.protocols/extend-type clojure-core-ns)
     'extend-protocol (macrofy 'extend-protocol sci.impl.protocols/extend-protocol clojure-core-ns)
     '-reified-methods (new-var '-reified-methods #(types/getMethods %))
     'reify* (new-var 'reify* reify/reify* clojure-core-ns)
     'reify (macrofy 'reify #?(:cljd reify/reify-macro :clj reify/reify :cljs reify/reify) clojure-core-ns)
     'protocol-type-impl (new-var 'protocol-type-impl types/type-impl)
     #?@(:clj ['proxy* (new-var 'proxy* proxy/proxy*)
               'proxy (macrofy 'proxy proxy/proxy clojure-core-ns)
               'proxy-super (copy-var proxy-super clojure-core-ns {:macro true})
               'proxy-call-with-super (copy-core-var proxy-call-with-super)
               'update-proxy (copy-core-var update-proxy)
               'proxy-mappings (copy-core-var proxy-mappings)])
     'satisfies? (copy-var sci.impl.protocols/satisfies? clojure-core-ns {:name 'satisfies?})
     ;; end protocols
     ;; IDeref as protocol
     'deref #?(:cljs (copy-core-var deref)
               :default (copy-var core-protocols/deref* clojure-core-ns {:name 'deref}))
     #?@(:cljd ['-deref (new-var '-deref core-protocols/-deref)
                'IDeref core-protocols/deref-protocol]
         :cljs ['-deref (new-var '-deref -deref)
                'IDeref core-protocols/deref-protocol])
     ;; end IDeref as protocol
     ;; IAtom / ISwap as protocol
     'swap! #?(:cljs (copy-core-var swap!)
               :default (copy-var core-protocols/swap!* clojure-core-ns {:name 'swap!}))
     'compare-and-set! #?(:cljd (copy-core-var compare-and-set!)
                          :clj (copy-var core-protocols/compare-and-set!* clojure-core-ns {:name 'compare-and-set!})
                          :cljs (copy-core-var compare-and-set!))
     #?@(:cljd ['IReset core-protocols/reset-protocol
                'ISwap core-protocols/swap-protocol
                '-swap! (new-var '-swap! core-protocols/-swap!)
                '-reset! (new-var '-reset! core-protocols/-reset!)]
         :cljs ['IReset core-protocols/reset-protocol
                'ISwap core-protocols/swap-protocol
                '-swap! (new-var '-swap! -swap!)
                '-reset! (new-var '-reset! -reset!)])
     ;; in CLJS swap-vals! and reset-vals! are going through the other protocols
     #?@(:clj ['swap-vals! (copy-var core-protocols/swap-vals!* clojure-core-ns {:name 'swap-vals!})
               'reset-vals! (copy-var core-protocols/reset-vals!* clojure-core-ns {:name 'reset-vals!})])

     #?@(:cljd ['IRecord (utils/new-var 'IRecord {:protocol IRecord :ns clojure-core-ns}
                                        {:ns clojure-core-ns})
                'IFn core-protocols/ifn-protocol
                '-invoke (new-var '-invoke types/sci-invoke)]
         :cljs ['IRecord (utils/new-var 'IRecord {:protocol IRecord :ns clojure-core-ns}
                                        {:ns clojure-core-ns})
                'IPrintWithWriter core-protocols/print-writer-protocol
                '-pr-writer (new-var '-pr-writer -pr-writer)
                'IFn core-protocols/ifn-protocol
                '-invoke (new-var '-invoke types/sci-invoke)])
     ;; cljs data structures
     #?@(:cljs ['Delay (copy-var Delay clojure-core-ns)])
     #?@(:cljs ['PersistentQueue (copy-var PersistentQueue clojure-core-ns)])
     #?@(:cljs ['LazySeq (copy-var LazySeq clojure-core-ns)])
     ;; end cljs data structures
     ;; private
     'has-root-impl (copy-var has-root-impl clojure-core-ns)
     ;; used in with-local-vars
     '-new-dynamic-var (new-var '-new-dynamic-var #(sci.impl.utils/new-var (gensym) nil {:dynamic true}))
     ;; used in let-fn
     '-new-var (new-var '-new-var #(sci.impl.utils/new-var (gensym) nil))
     '-add-loaded-lib (copy-var -add-loaded-lib clojure-core-ns)
     ;; end private
     '.. (macrofy '.. double-dot)
     '= (copy-core-var =)
     '< (copy-core-var <)
     '<= (copy-core-var <=)
     '> (copy-core-var >)
     '>= (copy-core-var >=)
     '+ (copy-core-var +)
     '- (copy-core-var -)
     '* (copy-core-var *)
     '/ (copy-core-var /)
     '== (copy-core-var ==)
     '-> (macrofy '-> ->*)
     '->> (macrofy '->> ->>*)
     'as-> (macrofy 'as-> as->*)
     'comment (macrofy 'comment comment*)
     'add-watch #?(:clj (copy-var core-protocols/add-watch* clojure-core-ns {:name 'add-watch})
                   :default (copy-core-var add-watch))
     'remove-watch #?(:clj (copy-var core-protocols/remove-watch* clojure-core-ns {:name 'remove-watch})
                      :default (copy-core-var remove-watch))
     #?@(:clj ['set-validator! (copy-var core-protocols/set-validator!* clojure-core-ns {:name 'set-validator!})
               'get-validator (copy-var core-protocols/get-validator* clojure-core-ns {:name 'get-validator})]
         :cljs ['set-validator! (copy-core-var set-validator!)
                'get-validator (copy-core-var get-validator)])
     'aclone (copy-core-var aclone)
     'aget #?(:cljd (copy-core-var aget)
              :clj (copy-var aget* clojure-core-ns {:name 'aget :inlined aget*})
              :default (copy-core-var aget))
     'alias (copy-var sci-alias clojure-core-ns {:name 'alias})
     'all-ns (copy-var sci-all-ns clojure-core-ns {:name 'all-ns})
     'alter-meta! #?(:cljd (new-var 'alter-meta! sci.impl.utils/alter-meta!* clojure-core-ns)
                     :default (copy-core-var alter-meta!))
     'alter-var-root (copy-core-var sci.impl.vars/alter-var-root)
     'amap (macrofy 'amap amap*)
     #?@(:cljd [] :default ['ancestors (copy-var hierarchies/ancestors* clojure-core-ns {:name 'ancestors})])
     'and (macrofy 'and and*)
     #?@(:clj ['aset (copy-var aset* clojure-core-ns {:name 'aset})]
         :default ['aset (copy-core-var aset)])
     #?@(:clj ['aset-boolean (copy-core-var aset-boolean)
               #?@(:cljd [] :default ['aset-byte (copy-core-var aset-byte)])
               #?@(:cljd [] :default ['aset-char (copy-core-var aset-char)])
               #?@(:cljd [] :default ['aset-double (copy-core-var aset-double)])
               #?@(:cljd [] :default ['aset-float (copy-core-var aset-float)])
               #?@(:cljd [] :default ['aset-int (copy-core-var aset-int)])
               #?@(:cljd [] :default ['aset-long (copy-core-var aset-long)])
               #?@(:cljd [] :default ['aset-short (copy-core-var aset-short)])])
     'alength #?(:cljd (copy-core-var alength)
                 :clj (copy-var alength clojure-core-ns {:inlined
                                                         (fn [arr]
                                                           (java.lang.reflect.Array/getLength arr))})
                 :cljs (copy-core-var alength))
     'any? (copy-core-var any?)
     'apply (copy-core-var apply)
     'areduce (macrofy 'areduce areduce*)
     #?@(:cljs ['array? (copy-core-var array?)])
     #?@(:cljs ['array (copy-core-var array)])
     #?@(:cljs ['array-list (copy-var array-list* clojure-core-ns
                                      {:copy-meta-from cljs.core/array-list})])
     #?@(:cljs ['array-seq (copy-core-var array-seq)])
     ;; cljd has no array-map, syntax-quoted map literals expand to it
     #?@(:cljd ['array-map (new-var 'array-map hash-map clojure-core-ns)]
         :default ['array-map (copy-core-var array-map)])
     '*assert* assert-var
     'assert (macrofy 'assert assert*)
     'assoc (copy-core-var assoc)
     'assoc! (copy-core-var assoc!)
     'assoc-in (copy-core-var assoc-in)
     'associative? (copy-core-var associative?)
     'atom (copy-core-var atom)
     #?@(:clj ['bean (copy-core-var bean)])
     'binding (macrofy 'binding sci-binding)
     'binding-conveyor-fn (copy-core-var sci.impl.vars/binding-conveyor-fn)
     'bit-and-not (copy-core-var bit-and-not)
     #?@(:clj ['bit-clear (copy-core-var bit-clear)])
     'bit-set (copy-core-var bit-set)
     'bit-shift-left (copy-core-var bit-shift-left)
     'bit-shift-right (copy-core-var bit-shift-right)
     'bit-xor (copy-core-var bit-xor)
     'bound? (copy-var sci-bound? clojure-core-ns {:name 'bound?})
     'boolean (copy-core-var boolean)
     'boolean? (copy-core-var boolean?)
     #?@(:cljd [] :default ['booleans (copy-core-var booleans)])
     'butlast (copy-core-var butlast)
     #?@(:cljd [] :default ['bytes (copy-core-var bytes)])
     'bit-test (copy-core-var bit-test)
     'bit-and (copy-core-var bit-and)
     'bound-fn (macrofy 'bound-fn sci-bound-fn)
     'bound-fn* (copy-var bound-fn* clojure-core-ns)
     'bounded-count (copy-core-var bounded-count)
     'bit-or (copy-core-var bit-or)
     'bit-flip (copy-core-var bit-flip)
     'bit-not (copy-core-var bit-not)
     #?@(:cljd [] :default ['byte (copy-core-var byte)])
     'cat (copy-core-var cat)
     'case (macrofy 'case case**)
     'char (copy-core-var char)
     'char? (copy-core-var char?)
     #?@(:clj ['class? (copy-var (fn [x] (or (class? x) (instance? sci.lang.Type x)))
                                clojure-core-ns {:name 'class?})])
     #?@(:cljs ['clj->js (copy-core-var clj->js)])
     'cond (macrofy 'cond cond*)
     'cond-> (macrofy 'cond-> cond->*)
     'cond->> (macrofy 'cond->> cond->>*)
     'condp (macrofy 'condp condp*)
     #?@(:clj ['import (macrofy 'import import*)])
     'conj (copy-core-var conj)
     'conj! (copy-core-var conj!)
     'cons (copy-core-var cons)
     'contains? (copy-core-var contains?)
     'count (copy-core-var count)
     'cycle (copy-core-var cycle)
     'comp (copy-core-var comp)
     'concat (copy-core-var concat)
     #?@(:cljd [] :default ['comparator (copy-core-var comparator)])
     'coll? (copy-core-var coll?)
     'compare (copy-core-var compare)
     'complement (copy-core-var complement)
     'constantly (copy-core-var constantly)
     #?@(:cljd [] :default ['chars (copy-core-var chars)])
     'completing (copy-core-var completing)
     'counted? (copy-core-var counted?)
     'chunk (copy-core-var chunk)
     'chunk-append (copy-core-var chunk-append)
     'chunk-buffer (copy-core-var chunk-buffer)
     'chunk-cons (copy-core-var chunk-cons)
     'chunk-first (copy-core-var chunk-first)
     'chunk-rest (copy-core-var chunk-rest)
     'chunk-next (copy-core-var chunk-next)
     'chunked-seq? (copy-core-var chunked-seq?)
     'dec (copy-core-var dec)
     'declare (macrofy 'declare declare*)
     'dedupe (copy-core-var dedupe)
     'defmacro (macrofy 'defmacro fns/defmacro*)
     'defn  (macrofy 'defn fns/defn*)
     'defn- (macrofy 'defn- defn-*)
     'defonce (macrofy 'defonce defonce*)
     'defrecord (macrofy 'defrecord sci.impl.records/defrecord-macro clojure-core-ns)
     'deftype (macrofy 'deftype sci.impl.deftype/deftype-macro
                       clojure-core-ns)
     'delay (macrofy 'delay delay*)
     'delay? (copy-core-var delay?)
     #?@(:clj ['deliver (copy-core-var deliver)])
     #?@(:cljs ['demunge (copy-core-var cljs.core/demunge)])
     #?@(:cljd [] :default ['derive (copy-var hierarchies/derive* clojure-core-ns {:name 'derive})])
     #?@(:cljd [] :default ['descendants (copy-var hierarchies/descendants* clojure-core-ns {:name 'descendants})])
     'destructure (copy-var destructure/destructure clojure-core-ns)
     'dissoc (copy-core-var dissoc)
     'dissoc! (copy-core-var dissoc!)
     'distinct (copy-core-var distinct)
     'distinct? (copy-core-var distinct?)
     'disj (copy-core-var disj)
     'disj! (copy-core-var disj!)
     'doall (copy-core-var doall)
     'dorun (copy-core-var dorun)
     'doseq   (macrofy 'doseq doseq-macro/expand-doseq)
     'dotimes (macrofy 'dotimes dotimes*)
     'doto (macrofy 'doto doto*)
     'double (copy-core-var double)
     #?@(:cljd [] :default ['double-array (copy-core-var double-array)])
     'double? (copy-core-var double?)
     'drop (copy-core-var drop)
     'drop-last (copy-core-var drop-last)
     'drop-while (copy-core-var drop-while)
     #?@(:cljd [] :default ['doubles (copy-core-var doubles)])
     'eduction (copy-core-var eduction)
     #?@(:cljd [] :default ['->Eduction (copy-core-var ->Eduction)])
     'empty (copy-core-var empty)
     'empty? (copy-core-var empty?)
     #?@(:clj ['enumeration-seq (copy-core-var enumeration-seq)])
     'eval (copy-var eval* clojure-core-ns {:copy-meta-from 'clojure.core/eval})
     'even? (copy-core-var even?)
     'every? (copy-core-var every?)
     'every-pred (copy-core-var every-pred)
     'ensure-reduced (copy-core-var ensure-reduced)
     'ex-data (copy-core-var ex-data)
     'ex-info (copy-core-var ex-info)
     'ex-message (copy-core-var ex-message)
     'ex-cause (copy-core-var ex-cause)
     #?@(:cljs ['exists? (copy-var exists? clojure-core-ns {:macro true
                                                            :name 'exists?})])
     'find-ns (copy-var sci-find-ns clojure-core-ns {:name 'find-ns})
     'create-ns (copy-var sci-create-ns clojure-core-ns {:name 'create-ns})
     'in-ns (copy-var sci-in-ns clojure-core-ns {:name 'in-ns})
     'find-var (copy-var sci-find-var clojure-core-ns {:name 'find-var})
     'first (copy-core-var first)
     'float? (copy-core-var float?)
     #?@(:cljd [] :default ['floats (copy-core-var floats)])
     'fn (macrofy 'fn fns/fn**)
     'fnil (copy-core-var fnil)
     'fnext (copy-core-var fnext)
     'ffirst (copy-core-var ffirst)
     'flatten (copy-core-var flatten)
     'false? (copy-core-var false?)
     'filter (copy-core-var filter)
     'filterv (copy-core-var filterv)
     'find (copy-core-var find)
     'frequencies (copy-core-var frequencies)
     'float (copy-core-var float)
     'fn? (copy-core-var fn?)
     'for (macrofy 'for for-macro/expand-for)
     'force (copy-core-var force)
     'get (copy-core-var get)
     'get-thread-binding-frame-impl (new-var 'get-thread-binding-frame-impl sci.impl.vars/get-thread-binding-frame)
     #?@(:clj ['get-thread-bindings (copy-var sci.impl.vars/get-thread-bindings clojure-core-ns {:name 'get-thread-bindings})])
     'get-in (copy-core-var get-in)
     'group-by (copy-core-var group-by)
     'gensym (copy-core-var gensym)
     'halt-when (copy-core-var halt-when)
     'hash (copy-core-var hash)
     'hash-combine (copy-core-var hash-combine)
     'hash-map (copy-core-var hash-map)
     'hash-set (copy-core-var hash-set)
     'hash-ordered-coll (copy-core-var hash-ordered-coll)
     'hash-unordered-coll (copy-core-var hash-unordered-coll)
     'ident? (copy-core-var ident?)
     'identical? (copy-core-var identical?)
     'identity (copy-core-var identity)
     'if-let (macrofy 'if-let if-let*)
     'if-some (macrofy 'if-some if-some*)
     'if-not (macrofy 'if-not if-not*)
     'ifn? (copy-var core-protocols/sci-ifn? clojure-core-ns {:name 'ifn?})
     'inc (copy-core-var inc)
     'inst? #?(:clj (copy-var protocols/inst?* clojure-core-ns {:name 'inst?})
               :default (copy-core-var inst?))
     'inst-ms #?(:clj (copy-var core-protocols/inst-ms clojure-core-ns {:name 'inst-ms})
                 :default (copy-core-var inst-ms))
     #?@(:clj ['Inst core-protocols/inst-protocol
               'inst-ms* (new-var 'inst-ms* core-protocols/inst-ms*
                                  clojure-core-ns {:arglists '([inst])})])
     'instance? (copy-var protocols/instance-impl clojure-core-ns {:name 'instance?})
     #?@(:cljd [] :default ['int-array (copy-core-var int-array)])
     'interleave (copy-core-var interleave)
     'intern (copy-var sci-intern clojure-core-ns {:name 'intern})
     'into (copy-core-var into)
     'iterate (copy-core-var iterate)
     #?@(:clj ['iterator-seq (copy-core-var iterator-seq)])
     'int (copy-core-var int)
     'int? (copy-core-var int?)
     'interpose (copy-core-var interpose)
     'indexed? (copy-core-var indexed?)
     'integer? (copy-core-var integer?)
     #?@(:cljd [] :default ['ints (copy-core-var ints)])
     'into-array (copy-core-var into-array)
     #?@(:cljd [] :default ['isa? (copy-var hierarchies/isa?* clojure-core-ns {:name 'isa?})])
     #?@(:cljs ['js->clj (copy-core-var js->clj)])
     #?@(:cljs ['js-obj (copy-core-var js-obj)])
     #?@(:cljs ['js-keys (copy-core-var js-keys)])
     #?@(:cljs ['js-delete (copy-core-var js-delete)])
     #?@(:cljs ['js-in (copy-var js-in clojure-core-ns {:copy-meta-from clojure.core/js-in})])
     'juxt (copy-core-var juxt)})
   (avoid-method-too-large
    {'keep (copy-core-var keep)
     'keep-indexed (copy-core-var keep-indexed)
     'key (copy-core-var key)
     'keys (copy-core-var keys)
     'keyword (copy-core-var keyword)
     'keyword? (copy-core-var keyword?)
     #?@(:cljs ['keyword-identical? (copy-core-var keyword-identical?)])
     'last (copy-core-var last)
     'lazy-seq (macrofy 'lazy-seq lazy-seq*)
     'lazy-cat (macrofy 'lazy-cat lazy-cat*)
     'let (macrofy 'let let**)
     'letfn (macrofy 'letfn letfn*)
     'load-reader (copy-var load-reader clojure-core-ns {:copy-meta-from 'clojure.core/load-reader})
     'load-string (copy-var load-string clojure-core-ns {:copy-meta-from 'clojure.core/load-string})
     'loaded-libs (copy-var loaded-libs* clojure-core-ns {:name 'loaded-libs})
     'loop (macrofy 'loop loop**)
     'long (copy-core-var long)
     'list (copy-core-var list)
     'list? (copy-core-var list?)
     #?@(:cljd [] :default ['longs (copy-core-var longs)])
     'list* (copy-core-var list*)
     #?@(:cljd [] :default ['long-array (copy-core-var long-array)])
     'macroexpand (copy-var macroexpand* clojure-core-ns {:name 'macroexpand})
     'macroexpand-1 (copy-var macroexpand-1* clojure-core-ns {:name 'macroexpand-1})
     #?@(:cljd [] :default ['make-array (copy-core-var make-array)])
     #?@(:cljd [] :default ['make-hierarchy (copy-core-var make-hierarchy)])
     'map (copy-core-var map)
     'map? (copy-core-var map?)
     'map-indexed (copy-core-var map-indexed)
     'map-entry? (copy-core-var map-entry?)
     'mapv (copy-core-var mapv)
     'mapcat (copy-core-var mapcat)
     'max (copy-core-var max)
     'max-key (copy-core-var max-key)
     'meta (copy-core-var meta)
     'memfn (copy-var memfn clojure-core-ns {:macro true})
     'memoize (copy-core-var memoize)
     'merge (copy-var merge clojure-core-ns)
     'merge-with (copy-core-var merge-with)
     'min (copy-core-var min)
     'min-key (copy-core-var min-key)
     #?@(:cljd [] :default ['munge (copy-core-var munge)])
     'mod (copy-core-var mod)
     'name (copy-core-var name)
     'namespace (copy-core-var namespace)
     'nfirst (copy-core-var nfirst)
     'not (copy-core-var not)
     'not= (copy-core-var not=)
     'not-every? (copy-core-var not-every?)
     'neg? (copy-core-var neg?)
     'neg-int? (copy-core-var neg-int?)
     'nth (copy-core-var nth)
     'nthnext (copy-core-var nthnext)
     'nthrest (copy-core-var nthrest)
     'nil? (copy-core-var nil?)
     'nat-int? (copy-core-var nat-int?)
     'ns (macrofy 'ns ns*)
     'ns-resolve (copy-var sci-ns-resolve clojure-core-ns {:name 'ns-resolve})
     'number? (copy-core-var number?)
     'not-empty (copy-core-var not-empty)
     'not-any? (copy-core-var not-any?)
     'next (copy-core-var next)
     'nnext (copy-core-var nnext)
     'ns-aliases (copy-var sci-ns-aliases clojure-core-ns {:name 'ns-aliases})
     'ns-imports (copy-var sci-ns-imports clojure-core-ns {:name 'ns-imports})
     'ns-interns (copy-var sci-ns-interns clojure-core-ns {:name 'ns-interns})
     'ns-publics (copy-var sci-ns-publics clojure-core-ns {:name 'ns-publics})
     'ns-refers (copy-var sci-ns-refers clojure-core-ns {:name 'ns-refers})
     'ns-map (copy-var sci-ns-map clojure-core-ns {:name 'ns-map})
     'ns-unmap (copy-var sci-ns-unmap clojure-core-ns {:name 'ns-unmap})
     'ns-unalias (copy-var sci-ns-unalias clojure-core-ns {:name 'ns-unalias})
     'ns-name (copy-var sci-ns-name clojure-core-ns {:name 'ns-name})
     'odd? (copy-core-var odd?)
     #?@(:cljs ['object? (copy-core-var object?)])
     #?@(:cljd [] :default ['object-array (copy-core-var object-array)])
     'or (macrofy 'or or*)
     #?@(:cljd [] :default ['parents (copy-var hierarchies/parents* clojure-core-ns {:name 'parents})])
     'peek (copy-core-var peek)
     'pop (copy-core-var pop)
     'pop! (copy-core-var pop!)
     'pop-thread-bindings (copy-core-var sci.impl.vars/pop-thread-bindings)
     'pos? (copy-core-var pos?)
     'pos-int? (copy-core-var pos-int?)
     'partial (copy-core-var partial)
     'partition (copy-core-var partition)
     'partition-all (copy-core-var partition-all)
     'partition-by (copy-core-var partition-by)
     'persistent! (copy-core-var persistent!)
     #?@(:clj ['promise (copy-core-var promise)])
     'push-thread-bindings (copy-var sci.impl.vars/push-thread-bindings clojure-core-ns {:name 'push-thread-bindings})
     'qualified-ident? (copy-core-var qualified-ident?)
     'qualified-symbol? (copy-core-var qualified-symbol?)
     'qualified-keyword? (copy-core-var qualified-keyword?)
     'quot (copy-core-var quot)
     #?@(:cljs ['random-uuid (copy-core-var random-uuid)])
     're-seq (copy-core-var re-seq)
     'refer (copy-var sci-refer clojure-core-ns {:name 'refer})
     'refer-clojure (macrofy 'refer-clojure sci-refer-clojure)
     #?@(:cljs ['refer-global (copy-var refer-global* clojure-core-ns {:macro true
                                                                       :copy-meta-from 'cljs.core/refer-global})
                'require-global (copy-var require-global* clojure-core-ns {:macro true
                                                                           :copy-meta-from 'cljs.core/require-global})])
     're-find (copy-core-var re-find)
     #?@(:clj ['re-groups (copy-core-var re-groups)])
     're-pattern (copy-core-var re-pattern)
     #?@(:clj ['re-matcher (copy-core-var re-matcher)])
     're-matches (copy-core-var re-matches)
     'realized? (copy-core-var realized?)
     'rem (copy-core-var rem)
     'remove (copy-core-var remove)
     'remove-ns (copy-var sci-remove-ns clojure-core-ns {:name 'remove-ns})
     'require (copy-var require clojure-core-ns {:copy-meta-from 'clojure.core/require})
     'reset-meta! #?(:cljd (new-var 'reset-meta! sci.impl.utils/reset-meta!** clojure-core-ns)
                     :default (copy-core-var reset-meta!))
     'rest (copy-core-var rest)
     'repeatedly (copy-core-var repeatedly)
     'reverse (copy-core-var reverse)
     'rand-int (copy-core-var rand-int)
     'rand-nth (copy-core-var rand-nth)
     'range (copy-core-var range)
     'record? (copy-core-var record?)
     'reduce (copy-core-var reduce)
     'reduce-kv (copy-core-var reduce-kv)
     'reduced (copy-core-var reduced)
     'reduced? (copy-core-var reduced?)
     'req! (copy-var req! clojure-core-ns)
     'reset! #?(:cljs (copy-core-var reset!)
                :default (copy-var core-protocols/reset!* clojure-core-ns {:name 'reset!}))
     'reset-thread-binding-frame-impl (new-var 'reset-thread-binding-frame-impl sci.impl.vars/reset-thread-binding-frame)
     'resolve (copy-var sci-resolve clojure-core-ns {:name 'resolve})
     #?@(:cljd [] :default ['reversible? (copy-core-var reversible?)])
     'rsubseq (copy-core-var rsubseq)
     'reductions (copy-core-var reductions)
     'rand (copy-core-var rand)
     'replace (copy-core-var replace)
     'rseq (copy-core-var rseq)
     'random-sample (copy-core-var random-sample)
     'repeat (copy-core-var repeat)
     'requiring-resolve (copy-var sci-requiring-resolve clojure-core-ns {:name 'requiring-resolve})
     'run! (copy-core-var run!)
     'set? (copy-core-var set?)
     'sequential? (copy-core-var sequential?)
     'select-keys (copy-core-var select-keys)
     'selector (macrofy 'selector selector)
     #?@(:clj ['short-array (copy-core-var short-array)])
     'simple-keyword? (copy-core-var simple-keyword?)
     'simple-symbol? (copy-core-var simple-symbol?)
     'some? (copy-core-var some?)
     'some-vals (copy-var some-vals clojure-core-ns)
     'some-> (macrofy 'some-> some->*)
     'some->> (macrofy 'some->> some->>*)
     'string? (copy-core-var string?)
     'str (copy-core-var str)
     'second (copy-core-var second)
     'set (copy-core-var set)
     'seq (copy-core-var seq)
     'seq-to-map-for-destructuring (copy-var seq-to-map-for-destructuring clojure-core-ns)
     'seq? (copy-core-var seq?)
     #?@(:cljd [] :default ['short (copy-core-var short)])
     'shuffle (copy-core-var shuffle)
     'sort (copy-core-var sort)
     'sort-by (copy-core-var sort-by)
     #?@(:cljs ['this-as (macrofy 'this-as this-as clojure-core-ns)])
     #?@(:cljd [] :default ['test (copy-core-var test)])
     'thread-bound? (copy-var sci-thread-bound? clojure-core-ns {:name 'thread-bound?})
     'time (copy-var time clojure-core-ns {:macro true})
     'subs (copy-core-var subs)
     #?@(:clj ['supers (copy-core-var supers)])
     'symbol (copy-var symbol* clojure-core-ns {:name 'symbol})
     'symbol? (copy-core-var symbol?)
     'system-time (copy-var #?(:cljd system-time
                               :clj system-time
                               :cljs system-time) clojure-core-ns)
     #?@(:cljd [] :default ['special-symbol? (copy-core-var special-symbol?)])
     'subvec (copy-core-var subvec)
     'some-fn (copy-core-var some-fn)
     'some (copy-core-var some)
     'split-at (copy-core-var split-at)
     'split-with (copy-core-var split-with)
     'sorted-set (copy-core-var sorted-set)
     'subseq (copy-core-var subseq)
     'sorted-set-by (copy-core-var sorted-set-by)
     'sorted-map-by (copy-core-var sorted-map-by)
     'sorted-map (copy-core-var sorted-map)
     #?@(:cljd [] :default ['sorted? (copy-core-var sorted?)])
     'simple-ident? (copy-core-var simple-ident?)
     'sequence (copy-core-var sequence)
     'seqable? (copy-core-var seqable?)
     #?@(:cljd [] :default ['shorts (copy-core-var shorts)])
     'tagged-literal (copy-core-var tagged-literal)
     'tagged-literal? (copy-core-var tagged-literal?)
     'take (copy-core-var take)
     'take-last (copy-core-var take-last)
     'take-nth (copy-core-var take-nth)
     'take-while (copy-core-var take-while)
     'the-ns (copy-var sci-the-ns clojure-core-ns {:name 'the-ns})
     'trampoline (copy-core-var trampoline)
     'transduce (copy-core-var transduce)
     'transient (copy-core-var transient)
     'tree-seq (copy-core-var tree-seq)
     'type (copy-var sci.impl.types/type-impl2 clojure-core-ns {:name 'type})
     'true? (copy-core-var true?)
     'to-array (copy-core-var to-array)
     #?@(:cljd [] :default ['to-array-2d (copy-core-var to-array-2d)])
     'update (copy-core-var update)
     'update-in (copy-core-var update-in)
     'uri? (copy-core-var uri?)
     'uuid? (copy-core-var uuid?)
     #?@(:cljd [] :default ['unchecked-dec (copy-core-var unchecked-dec)])
     #?@(:cljd [] :default ['unchecked-inc-int (copy-core-var unchecked-inc-int)])
     #?@(:cljd [] :default ['unchecked-long (copy-core-var unchecked-long)])
     #?@(:cljd [] :default ['unchecked-negate (copy-core-var unchecked-negate)])
     #?@(:cljd [] :default ['unchecked-remainder-int (copy-core-var unchecked-remainder-int)])
     #?@(:cljd [] :default ['unchecked-subtract-int (copy-core-var unchecked-subtract-int)])
     'unsigned-bit-shift-right (copy-core-var unsigned-bit-shift-right)
     #?@(:cljd [] :default ['unchecked-float (copy-core-var unchecked-float)])
     #?@(:cljd [] :default ['unchecked-add-int (copy-core-var unchecked-add-int)])
     #?@(:cljd [] :default ['unchecked-double (copy-core-var unchecked-double)])
     #?@(:cljd [] :default ['unchecked-multiply-int (copy-core-var unchecked-multiply-int)])
     #?@(:cljd [] :default ['unchecked-int (copy-core-var unchecked-int)])
     #?@(:cljd [] :default ['unchecked-multiply (copy-core-var unchecked-multiply)])
     #?@(:cljd [] :default ['unchecked-dec-int (copy-core-var unchecked-dec-int)])
     #?@(:cljd [] :default ['unchecked-add (copy-core-var unchecked-add)])
     'unreduced (copy-core-var unreduced)
     #?@(:cljd [] :default ['unchecked-divide-int (copy-core-var unchecked-divide-int)])
     #?@(:cljd [] :default ['unchecked-subtract (copy-core-var unchecked-subtract)])
     #?@(:cljd [] :default ['unchecked-negate-int (copy-core-var unchecked-negate-int)])
     #?@(:cljd [] :default ['unchecked-inc (copy-core-var unchecked-inc)])
     #?@(:cljd [] :default ['unchecked-char (copy-core-var unchecked-char)])
     #?@(:cljd [] :default ['unchecked-byte (copy-core-var unchecked-byte)])
     #?@(:cljd [] :default ['unchecked-short (copy-core-var unchecked-short)])
     #?@(:cljs ['unchecked-get (copy-var aget clojure-core-ns {:copy-meta-from 'clojure.core/unchecked-get})
                'unchecked-set (copy-var aset clojure-core-ns {:copy-meta-from 'clojure.core/unchecked-set})])
     #?@(:cljs ['undefined? (copy-core-var undefined?)])
     #?@(:cljd [] :default ['underive (copy-var hierarchies/underive* clojure-core-ns {:name 'underive})])
     'unquote (doto (sci.impl.utils/new-var 'unquote nil {:ns clojure-core-ns})
                (sci.impl.vars/unbind))
     'use (copy-var use clojure-core-ns {:copy-meta-from 'clojure.core/use})
     'val (copy-core-var val)
     'vals (copy-core-var vals)
     'var? (copy-var sci.impl.utils/var? clojure-core-ns {:name 'var?})
     'var-get (copy-var sci.impl.vars/var-get clojure-core-ns {:name 'var-get})
     'var-set (copy-var sci.impl.vars/var-set clojure-core-ns {:name 'var-set})
     'vary-meta (copy-core-var vary-meta)
     'vec (copy-core-var vec)
     'vector (copy-core-var vector)
     'vector? (copy-core-var vector?)
     'volatile! (copy-core-var volatile!)
     'volatile? (copy-core-var volatile?)
     'vreset! (copy-core-var vreset!)
     'vswap! (macrofy 'vswap! vswap!)
     'when-first (macrofy 'when-first when-first*)
     'when-let (macrofy 'when-let when-let*)
     'when-some (macrofy 'when-some when-some*)
     'when (macrofy 'when when*)
     'when-not (macrofy 'when-not when-not*)
     'while (macrofy 'while while*)
     'with-bindings (macrofy 'with-bindings sci-with-bindings)
     'with-bindings* (copy-var with-bindings* clojure-core-ns)
     'with-local-vars (macrofy 'with-local-vars with-local-vars*)
     'with-meta (copy-core-var with-meta)
     'with-open (macrofy 'with-open with-open*)
     'with-redefs-fn (copy-var sci-with-redefs-fn clojure-core-ns {:name 'with-redefs-fn})
     'with-redefs (macrofy 'with-redefs sci-with-redefs)
     'zipmap (copy-core-var zipmap)
     'zero? (copy-core-var zero?)

     ;; -write comes from the IWriter protocol-vars entry below
     'locking (macrofy 'locking locking*)
     #?@(:cljd ['-lazy-seq* (new-var '-lazy-seq* (fn [f] (lazy-seq (f))) clojure-core-ns)
                '-delay* (new-var '-delay* (fn [f] (delay (f))) clojure-core-ns)
                ;; no unchecked math on cljd, alias to the checked variants
                'unchecked-inc (new-var 'unchecked-inc inc clojure-core-ns)
                'unchecked-dec (new-var 'unchecked-dec dec clojure-core-ns)
                'unchecked-add (new-var 'unchecked-add + clojure-core-ns)
                'unchecked-subtract (new-var 'unchecked-subtract - clojure-core-ns)
                'unchecked-multiply (new-var 'unchecked-multiply * clojure-core-ns)
                'unchecked-negate (new-var 'unchecked-negate - clojure-core-ns)
                'num (new-var 'num identity clojure-core-ns)])
     #?@(:clj ['-locking-impl (copy-var -locking-impl clojure-core-ns)])
     #?@(:clj ['+' (copy-core-var +')
               #?@(:cljd [] :default ['-' (copy-core-var -')])
               #?@(:cljd [] :default ['*' (copy-core-var *')])
               #?@(:cljd [] :default ['boolean-array (copy-core-var boolean-array)])
               #?@(:cljd [] :default ['byte-array (copy-core-var byte-array)])
               #?@(:cljd [] :default ['bigint (copy-core-var bigint)])
               #?@(:cljd [] :default ['bytes? (copy-core-var bytes?)])
               #?@(:cljd [] :default ['biginteger (copy-core-var biginteger)])
               #?@(:cljd [] :default ['bigdec (copy-core-var bigdec)])
               #?@(:cljd [] :default ['char-array (copy-core-var char-array)])
               #?@(:cljd [] :default ['char-escape-string (copy-core-var char-escape-string)])
               #?@(:cljd [] :default ['char-name-string (copy-core-var char-name-string)])
               #?@(:cljd [] :default ['class (copy-core-var class)])
               #?@(:cljd [] :default ['dec' (copy-core-var dec')])
               #?@(:cljd [] :default ['decimal? (copy-core-var decimal?)])
               #?@(:cljd [] :default ['denominator (copy-core-var denominator)])
               #?@(:cljd [] :default ['format (copy-core-var format)])
               #?@(:cljd [] :default ['float-array (copy-core-var float-array)])
               #?@(:cljd [] :default ['inc' (copy-core-var inc')])
               #?@(:cljd [] :default ['line-seq (copy-core-var line-seq)])
               #?@(:cljd [] :default ['num (copy-core-var num)])
               #?@(:cljd [] :default ['namespace-munge (copy-core-var namespace-munge)])
               #?@(:cljd [] :default ['numerator (copy-core-var numerator)])
               #?@(:cljd [] :default ['replicate (copy-core-var replicate)])
               #?@(:cljd [] :default ['rational? (copy-core-var rational?)])
               #?@(:cljd [] :default ['ratio? (copy-core-var ratio?)])
               #?@(:cljd [] :default ['rationalize (copy-core-var rationalize)])
               #?@(:cljd [] :default ['seque (copy-core-var seque)])
               #?@(:cljd [] :default ['xml-seq (copy-core-var xml-seq)])])})
   ;; the implementable cljs.core protocols as native protocol entries, so
   ;; sci code can implement them on deftype/defrecord/reify and extend them
   ;; with extend-type. IFn is implemented on SciType at the class level;
   ;; IDeref, ISwap, IReset and IPrintWithWriter come from
   ;; sci.impl.core-protocols; IRecord keeps its dedicated marker entry.
   ;; Deliberately absent internals: Fn, ASeq, APersistentVector, IChunk,
   ;; IChunkedSeq, IChunkedNext, IMultiFn, IDerefWithTimeout, IUUID, IDrop.
   #?(:cljs (sci.impl.copy-vars/protocol-vars
             clojure-core-ns
             ICloneable ICounted IEmptyableCollection ICollection IIndexed
             ISeq INext ILookup IAssociative IFind IMap IMapEntry ISet
             IStack IVector IMeta IWithMeta IReduce
             IKVReduce IEquiv IHash ISeqable ISequential IList IReversible
             ISorted IWriter IPending IWatchable IEditableCollection
             ITransientCollection ITransientAssociative ITransientMap
             ITransientVector ITransientSet IComparable
             INamed IAtom IVolatile IIterable Inst
             IEncodeJS IEncodeClojure))))

 (defn dir-fn
   [ns]
   (let [ctx (store/get-ctx)
         current-ns (sci.impl.utils/current-ns-name)
         the-ns (sci-the-ns* ctx
                            (get (sci-ns-aliases* ctx current-ns) ns ns))]
     (sort (map first (sci-ns-publics* ctx the-ns)))))

 (defn dir
   [_ _ nsname]
   `(doseq [v# (clojure.repl/dir-fn '~nsname)]
      (println v#)))

 (defn print-doc
   [m]
   (let [arglists (:arglists m)
         doc (:doc m)
         macro? (:macro m)
         special-form? (:special-form m)
         forms (:forms m)
         url (:url m)]
     (sci.impl.io/println "-------------------------")
     (sci.impl.io/println (str (when-let [ns* (:ns m)]
                                 (str (types/getName ns*) "/"))
                               (:name m)))
     (when forms
       (doseq [f forms]
         (sci.impl.io/println " " f)))
     (when arglists (sci.impl.io/println arglists))
     (when macro? (sci.impl.io/println "Macro"))
     (when special-form? (sci.impl.io/println "Special Form"))
     (when doc (sci.impl.io/println " " doc))
     (when url (sci.impl.io/println (str "\n  Please see http://clojure.org/" url)))))

 (defn doc
   [_ _ sym]
   ;; emit ~'resolve etc unqualified, the cljd host would qualify them into this ns
   (let [sym (get '{& fn catch try finally try} sym sym)]
     `(let [special-doc# (try (~'resolve '~'clojure.repl/special-doc) (catch #?(:cljs :default :default ~'Exception) ~'_ nil))
            special# (when special-doc# (special-doc# '~sym))]
        (if special#
          (~'clojure.repl/print-doc special#)
          (if-let [var# (~'resolve '~sym)]
            (when (~'var? var#)
              (~'clojure.repl/print-doc (meta var#)))
            (if-let [ns# (~'find-ns '~sym)]
              (~'clojure.repl/print-doc (assoc (meta ns#)
                                               :name (~'ns-name ns#)))))))))

 (defn find-doc
   "Prints documentation for any var whose documentation or name
   contains a match for re-string-or-pattern"
   [re-string-or-pattern]
   (let [re (re-pattern re-string-or-pattern)
         ans (sci-all-ns)
         ctx (store/get-ctx)
         ms (concat (mapcat #(sort-by :name (map meta (vals (sci-ns-interns* ctx %))))
                            ans)
                    (map #(assoc (meta %)
                                 :name (types/getName %)) ans)
                    #_(map special-doc (keys special-doc-map)))]
     (doseq [m ms
             :when (and (:doc m)
                        (or (re-find re (:doc m))
                            (re-find re (str (:name m)))))]
       (print-doc m))))

 (defn apropos
   "Given a regular expression or stringable thing, return a seq of all
   public definitions in all currently-loaded namespaces that match the
   str-or-pattern."
   [str-or-pattern]
   (let [ctx (store/get-ctx)
         matches? (if (instance? #?(:cljd RegExp :clj java.util.regex.Pattern :cljs js/RegExp) str-or-pattern)
                    #(re-find str-or-pattern (str %))
                    #(clojure.string/includes? (str %) (str str-or-pattern)))]
     (sort (mapcat (fn [ns]
                     (let [ns-name (str ns)]
                       (map #(symbol ns-name (str %))
                            (filter matches? (keys (sci-ns-publics* ctx ns))))))
                   (sci-all-ns)))))

 #_(defn source-fn
     "Returns a string of the source code for the given symbol, if it can
   find it.  This requires that the symbol resolve to a Var defined in
   a namespace for which the .clj is in the classpath.  Returns nil if
   it can't find the source.  For most REPL usage, 'source' is more
   convenient.

   Example: (source-fn 'filter)"
     [x]
     (when-let [v (resolve x)]
       (when-let [filepath (:file (meta v))]
         (when-let [strm (.getResourceAsStream (RT/baseLoader) filepath)]
           (with-open [rdr (LineNumberReader. (InputStreamReader. strm))]
             (dotimes [_ (dec (:line (meta v)))] (.readLine rdr))
             (let [text (StringBuilder.)
                   pbr (proxy [PushbackReader] [rdr]
                         (read [] (let [i (proxy-super read)]
                                    (.append text (char i))
                                    i)))
                   read-opts (if (.endsWith ^String filepath "cljc") {:read-cond :allow} {})]
               (if (= :unknown *read-eval*)
                 (throw (IllegalStateException. "Unable to read source while *read-eval* is :unknown."))
                 (read read-opts (PushbackReader. pbr)))
               (str text)))))))

 (defn source-fn
   "Returns a string of the source code for the given symbol, if it can
   find it.  This requires that the symbol resolve to a Var defined in
   a namespace for which the .clj is in the classpath.  Returns nil if
   it can't find the source.  For most REPL usage, 'source' is more
   convenient.

   Example: (source-fn 'filter)"
   [x]
   (let [ctx (store/get-ctx)]
     (when-let [
                v (sci-resolve* ctx x)]
       (let [{:keys [#?(:clj :file) :line :ns]} (meta v)]
         (when (and line ns)
           (when-let [source (or #?(:cljd nil
                                           :clj (when file
                                           (let [f (jio/file file)]
                                             (when (.exists f) (slurp f)))))
                                 (when-let [load-fn (:load-fn @(:env ctx))]
                                   (:source (load-fn {:namespace (types/getName ns)}))))]
             (let [lines (clojure.string/split source #"\n")
                   line (dec line)
                   start (clojure.string/join "\n" (drop line lines))
                   reader (read/source-logging-reader start)
                   res (parser/parse-next ctx reader {:source true})]
               (:source (meta res)))))))))

 (defn source
   "Prints the source code for the given symbol, if it can find it.
   This requires that the symbol resolve to a Var defined in a
   namespace for which the .clj is in the classpath.

   Example: (source filter)"
   [_ _ n]
   `(println (or (~'clojure.repl/source-fn '~n) (str "Source not found"))))

 #?(:clj
    (defn root-cause
      "Returns the initial cause of an exception or error by peeling off all of
   its wrappers"
      {:added "1.3"}
      [^Throwable t]
      (loop [cause t]
        (if (and (instance? clojure.lang.Compiler$CompilerException cause)
                 (not= (.source ^clojure.lang.Compiler$CompilerException cause) "NO_SOURCE_FILE"))
          cause
          (if-let [cause (.getCause cause)]
            (recur cause)
            cause)))))

 #?(:clj
    (defn demunge
      "Given a string representation of a fn class,
   as in a stack trace element, returns a readable version."
      {:added "1.3"}
      [fn-name]
      (clojure.lang.Compiler/demunge fn-name)))

 #?(:clj
    (defn stack-element-str
      "Returns a (possibly unmunged) string representation of a StackTraceElement"
      {:added "1.3"}
      [^StackTraceElement el]
      (let [file (.getFileName el)
            clojure-fn? (and file (or (.endsWith file ".clj")
                                      (.endsWith file ".cljc")
                                      (= "NO_SOURCE_FILE" file)))]
        (str (if clojure-fn?
               (demunge (.getClassName el))
               (str (.getClassName el) "." (.getMethodName el)))
             " (" (.getFileName el) ":" (.getLineNumber el) ")"))))

 #?(:clj
    (defn pst
      "Prints a stack trace of the exception, to the depth requested. If none supplied, uses the root cause of the
   most recent repl exception (*e), and a depth of 12."
      {:added "1.3"}
      ([] (pst 12))
      ([e-or-depth]
       (if (instance? Throwable e-or-depth)
         (pst e-or-depth 12)
         (let [e @*e]
           (pst (if (utils/callstack-of e) e (root-cause e)) e-or-depth))))
      ([^Throwable e depth]
       (sci.impl.vars/with-bindings {sci.impl.io/out @sci.impl.io/err}
         (if-let [callstack (utils/callstack-of e)]
           (let [^Throwable cause (if (:sci.impl/callstack (ex-data e)) (or (.getCause e) e) e)
                 info (ex-data cause)]
             (sci.impl.io/println (str (-> cause class .getSimpleName) " " (.getMessage cause)
                                       (when (and info (not (:sci.impl/callstack info)))
                                         (str " " (pr-str info)))))
             (doseq [line (take depth (sci.impl.callstack/format-stacktrace
                                       (sci.impl.callstack/stacktrace callstack)))]
               (sci.impl.io/println (str \tab line)))
             (when-let [c (.getCause cause)]
               (sci.impl.io/println "Caused by:")
               (pst c depth)))
           (do (sci.impl.io/println (str (-> e class .getSimpleName) " "
                                         (.getMessage e)
                                         (when-let [info (ex-data e)] (str " " (pr-str info)))))
               (let [st (.getStackTrace e)
                     cause (.getCause e)]
                 (doseq [el (take depth
                                  (remove #(#{"clojure.lang.RestFn" "clojure.lang.AFn"}
                                            (.getClassName ^StackTraceElement %))
                                          st))]
                   (sci.impl.io/println (str \tab (stack-element-str el))))
                 (when cause
                   (sci.impl.io/println "Caused by:")
                   (pst cause (min depth
                                   (+ 2 (- (count (.getStackTrace cause))
                                           (count st)))))))))))))

 (def clojure-repl-namespace (sci.lang/->Namespace 'clojure.repl nil))

 (def clojure-repl
   {:obj clojure-repl-namespace
    'dir-fn (new-var 'dir-fn dir-fn clojure-repl-namespace)
    'dir (macrofy 'dir dir clojure-repl-namespace)
    'print-doc (new-var 'print-doc print-doc clojure-repl-namespace {:private true})
    'doc (macrofy 'doc doc clojure-repl-namespace)
    'find-doc (new-var 'find-doc find-doc clojure-repl-namespace)
    'apropos (new-var 'apropos apropos clojure-repl-namespace)
    'source (macrofy 'source source clojure-repl-namespace)
    'source-fn (new-var 'source-fn source-fn clojure-repl-namespace)
    #?@(:clj ['pst (new-var 'pst pst clojure-repl-namespace)
              'stack-element-str (new-var 'stack-element-str stack-element-str clojure-repl-namespace)
              'demunge (new-var 'demunge demunge clojure-repl-namespace)])})

 (defn apply-template
   [argv expr values]
   (assert (vector? argv))
   (assert (every? symbol? argv))
   (walk/postwalk-replace (zipmap argv values) expr))

 (defn do-template
   [_ _ argv expr & values]
   (let [c (count argv)]
     `(do ~@(map (fn [a] (apply-template argv expr a))
                 (partition c values)))))

 (def clojure-template-namespace (sci.lang/->Namespace 'clojure.template nil))

 (def clojure-template
   {:obj clojure-template-namespace
    'apply-template (copy-var apply-template clojure-template-namespace)
    'do-template (macrofy 'do-template do-template clojure-template-namespace)})

 (def clojure-string-namespace (sci.lang/->Namespace 'clojure.string nil))
 (def clojure-set-namespace (sci.lang/->Namespace 'clojure.set nil))
 (def clojure-walk-namespace (sci.lang/->Namespace 'clojure.walk nil))
 (def clojure-edn-namespace (sci.lang/->Namespace 'clojure.edn nil))

 (def macroexpand-all
   (sci.lang/->Var (fn [form]
                    (let [ctx (store/get-ctx)]
                      (clojure.walk/prewalk
                       (fn [x]
                         (if (seq? x)
                           (mexpand/macroexpand ctx x) x))
                       form)))
                  'macroexpand-all
                  {:ns clojure-walk-namespace
                   :name 'macroexpand-all
                   :doc "Recursively performs all possible macroexpansions in form."}
                  false
                  nil
                  nil
                  clojure-walk-namespace))

 (def clojure-walk-ns
   {:obj clojure-walk-namespace
    'walk (copy-var clojure.walk/walk clojure-walk-namespace)
    'postwalk (copy-var clojure.walk/postwalk clojure-walk-namespace)
    'prewalk (copy-var clojure.walk/prewalk clojure-walk-namespace)
    #?@(:clj ['postwalk-demo (copy-var clojure.walk/postwalk-demo clojure-walk-namespace)
              'prewalk-demo (copy-var clojure.walk/prewalk-demo clojure-walk-namespace)])
    'keywordize-keys (copy-var clojure.walk/keywordize-keys clojure-walk-namespace)
    'stringify-keys (copy-var clojure.walk/stringify-keys clojure-walk-namespace)
    'prewalk-replace (copy-var clojure.walk/prewalk-replace clojure-walk-namespace)
    'postwalk-replace (copy-var clojure.walk/postwalk-replace clojure-walk-namespace)
    'macroexpand-all macroexpand-all})

 ;; necessary to work around method code too large error

 )

(macros/usetime
 ;; #_#?(:clj (alter-var-root #'clojure-core assoc
 ;;                       'locking (macrofy 'locking locking*)
 ;;                       '-locking-impl (copy-var -locking-impl clojure-core-ns))
 ;;  :cljs (set! clojure-core (assoc clojure-core
 ;;                                  'locking (macrofy 'locking locking*))))

 (def namespaces
   {#?@(:clj ['clojure.lang clojure-lang])
    'clojure.core clojure-core
    'clojure.string {:obj clojure-string-namespace
                     'blank? (copy-var clojure.string/blank? clojure-string-namespace)
                     'capitalize (copy-var clojure.string/capitalize clojure-string-namespace)
                     'ends-with? (copy-var clojure.string/ends-with? clojure-string-namespace)
                     'escape (copy-var clojure.string/escape clojure-string-namespace)
                     'includes? (copy-var clojure.string/includes? clojure-string-namespace)
                     'index-of (copy-var clojure.string/index-of clojure-string-namespace)
                     'join (copy-var clojure.string/join clojure-string-namespace)
                     'last-index-of (copy-var clojure.string/last-index-of clojure-string-namespace)
                     'lower-case (copy-var clojure.string/lower-case clojure-string-namespace)
                     'replace (copy-var clojure.string/replace clojure-string-namespace)
                     'replace-first (copy-var clojure.string/replace-first clojure-string-namespace)
                     'reverse (copy-var clojure.string/reverse clojure-string-namespace)
                     'split (copy-var clojure.string/split clojure-string-namespace)
                     'split-lines (copy-var clojure.string/split-lines clojure-string-namespace)
                     'starts-with? (copy-var clojure.string/starts-with? clojure-string-namespace)
                     'trim (copy-var clojure.string/trim clojure-string-namespace)
                     'trim-newline (copy-var clojure.string/trim-newline clojure-string-namespace)
                     'triml (copy-var clojure.string/triml clojure-string-namespace)
                     'trimr (copy-var clojure.string/trimr clojure-string-namespace)
                     'upper-case (copy-var clojure.string/upper-case clojure-string-namespace)
                     #?@(:clj ['re-quote-replacement (copy-var clojure.string/re-quote-replacement clojure-string-namespace)])}
    'clojure.set {:obj clojure-set-namespace
                  'difference (copy-var clojure.set/difference clojure-set-namespace)
                  'index (copy-var clojure.set/index clojure-set-namespace)
                  'intersection (copy-var clojure.set/intersection clojure-set-namespace)
                  'join (copy-var clojure.set/join clojure-set-namespace)
                  'map-invert (copy-var clojure.set/map-invert clojure-set-namespace)
                  'project (copy-var clojure.set/project clojure-set-namespace)
                  'rename (copy-var clojure.set/rename clojure-set-namespace)
                  'rename-keys (copy-var clojure.set/rename-keys clojure-set-namespace)
                  'select (copy-var clojure.set/select clojure-set-namespace)
                  'subset? (copy-var clojure.set/subset? clojure-set-namespace)
                  'superset? (copy-var clojure.set/superset? clojure-set-namespace)
                  'union (copy-var clojure.set/union clojure-set-namespace)}
    'clojure.walk clojure-walk-ns
    'clojure.template clojure-template
    'clojure.repl clojure-repl
    'clojure.edn {:obj clojure-edn-namespace
                  #?@(:cljd []
                      :default ['read (copy-var #?(:clj  clojure.edn/read
                                                   :cljs cljs.reader/read) clojure-edn-namespace)])
                  'read-string (copy-var
                                #?(:cljd cljd.edn/read-string
                                   :clj  clojure.edn/read-string
                                   :cljs cljs.reader/read-string) clojure-edn-namespace)}
    'sci.impl.records sci-impl-records
    'sci.impl.deftype sci-impl-deftype
    'sci.impl.protocols sci-impl-protocols
    #?@(:cljs ['sci.impl.async-await
                {:obj async-await-namespace
                 'resolve (new-var 'resolve promise-resolve async-await-namespace
                                   {:sci.impl/inlined promise-resolve})
                 'then (new-var 'then promise-then async-await-namespace
                                {:sci.impl/inlined promise-then})
                 'catch (new-var 'catch promise-catch async-await-namespace
                                 {:sci.impl/inlined promise-catch})
                 'catch-for-try (new-var 'catch-for-try promise-catch-for-try async-await-namespace
                                         {:sci.impl/inlined promise-catch-for-try})
                 'finally (new-var 'finally promise-finally async-await-namespace
                                   {:sci.impl/inlined promise-finally})}])}))
