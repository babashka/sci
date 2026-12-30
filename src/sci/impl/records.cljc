(ns sci.impl.records
  {:no-doc true}
  (:refer-clojure :exclude [defrecord record?])
  (:require [clojure.string :as str]
            #?(:cljd [sci.impl.multimethods :as mm])
            [sci.impl.types :as types]
            [sci.impl.utils :as utils]
            [sci.lang :as lang]))

#?(:cljd nil :clj (set! *warn-on-reflection* true))

#?(:clj
   (defn assert-no-jvm-interface [protocol protocol-name expr]
     (when (and (class? protocol)
                (not (= Object protocol)))
       (utils/throw-error-with-location
        (str "defrecord/deftype currently only support protocol implementations, found: " protocol-name)
        expr))))

#?(:cljd
   (def to-string
     (mm/->SciMultiFn 'to-string types/type-impl :default
                      (atom {:default
                             (fn [this]
                               (str (types/type-impl this) "@"
                                    (.toRadixString (hash this) 16)))})))
   :default
   (do (defmulti to-string #?(:clj types/type-method-dispatch :cljs types/type-impl))
       (defmethod to-string :default [this]
         (let [t (types/type-impl this)]
           (str t "@"
                #?(:clj (Integer/toHexString (hash this))
                   :cljs (.toString (hash this) 16)))))))

(defn clojure-str [v]
  (let [t (types/type-impl v)]
    (str "#" t (into {} v))))

(defprotocol SciPrintMethod
  (-sci-print-method [x w]))

#?(:cljd
   (deftype SciRecord [rec-name
                       type
                       basis-fields
                       type-meta
                       ext-map
                       ^:mutable my_hash]
     IRecord ;; marker interface

     IHash
     (-hash [_]
       (let [hq my_hash]
         (if (nil? hq)
           (let [type-hash (hash rec-name)
                 h (bit-xor type-hash (hash ext-map))]
             (set! my_hash h)
             h)
           hq)))

     IEquiv
     (-equiv [this other]
       (boolean
        (or (identical? this other)
            (when (instance? SciRecord other)
              (and (= rec-name (.-rec-name ^SciRecord other))
                   (= ext-map (.-ext-map ^SciRecord other)))))))

     IMeta
     (-meta [_]
       (meta ext-map))

     IWithMeta
     (-with-meta [_ m]
       (SciRecord. rec-name type basis-fields type-meta (with-meta ext-map m) my_hash))

     ILookup
     (-lookup [_ k]
       (get ext-map k))
     (-lookup [_ k else]
       (get ext-map k else))
     (-contains-key? [_ k]
       (contains? ext-map k))

     ICounted
     (-count [_]
       (count ext-map))

     ICollection
     (-conj [this entry]
       (if (vector? entry)
         (assoc this (nth entry 0) (nth entry 1))
         (reduce conj
                 this
                 entry)))

     IAssociative
     (-assoc [_ k v]
       (SciRecord. rec-name type basis-fields type-meta (assoc ext-map k v) nil))

     IMap
     (-dissoc [_ k]
       (if (contains? basis-fields k)
         (dissoc ext-map k)
         (SciRecord. rec-name type basis-fields type-meta (dissoc ext-map k) nil)))

     ISeqable
     (-seq [_]
       (seq ext-map))

     IPrint
     (-print [this sink]
       (.write ^StringSink sink (str "#" (types/type-impl this) (into {} ext-map))))

     IKVReduce
     (-kv-reduce [this f init]
       (reduce (fn [ret [k v]]
                 (f ret k v)) init this))

     sci.impl.types/SciTypeInstance
     (-get-type [_]
       type)

     IFn
     (-invoke [this] (types/sci-invoke this))
     (-invoke [this a] (types/sci-invoke this a))
     (-invoke [this a b] (types/sci-invoke this a b))
     (-invoke [this a b c] (types/sci-invoke this a b c))
     (-invoke [this a b c d] (types/sci-invoke this a b c d))
     (-invoke [this a b c d e] (types/sci-invoke this a b c d e))
     (-invoke [this a b c d e f] (types/sci-invoke this a b c d e f))
     (-invoke [this a b c d e f g] (types/sci-invoke this a b c d e f g))
     (-invoke [this a b c d e f g h] (types/sci-invoke this a b c d e f g h))
     (-invoke [this a b c d e f g h i] (types/sci-invoke this a b c d e f g h i))
     (-invoke-more [this a b c d e f g h i rest]
       (apply types/sci-invoke this a b c d e f g h i rest))
     (-apply [this args]
       (apply types/sci-invoke this args))

     Object
     (toString [this]
       (to-string this))))

#?(:cljd nil
   :clj
   (deftype SciRecord [rec-name
                       type
                       basis-fields
                       type-meta
                       ext-map
                       ^:unsynchronized-mutable my_hash
                       ^:unsynchronized-mutable my_hasheq]
     clojure.lang.IRecord ;; marker interface

     clojure.lang.IHashEq
     (hasheq [_]
       (let [hq my_hasheq]
         (if (zero? hq)
           (let [type-hash (hash rec-name)
                 h (int (bit-xor type-hash (clojure.lang.APersistentMap/mapHasheq ext-map)))]
             (set! my_hasheq h)
             h)
           hq)))
     (hashCode [_]
       (let [hq my_hash]
         (if (zero? hq)
           (let [h (int (clojure.lang.APersistentMap/mapHash ext-map))]
             (set! my_hash h)
             h)
           hq)))
     (equals [this other]
       (clojure.lang.APersistentMap/mapEquals this other))

     clojure.lang.IObj
     (meta [_]
       (let [m (meta ext-map)]
         (if-let [host-meta (:sci.impl/host-meta (meta type))]
           (merge m host-meta)
           m)))
     (withMeta [_ m]
       (SciRecord. rec-name type basis-fields type-meta (with-meta ext-map m) 0 0))

     clojure.lang.ILookup
     (valAt [_this k]
       (.valAt ^clojure.lang.ILookup ext-map k))
     (valAt [_ k else]
       (.valAt ^clojure.lang.ILookup ext-map k else))

     clojure.lang.IPersistentMap
     (count [_]
       (.count ^clojure.lang.IPersistentMap ext-map))
     (empty [_]
       (throw (UnsupportedOperationException. (str "Can't create empty: " (str rec-name)))))
     (cons [this e]
       ((var clojure.core/imap-cons) this e))
     (equiv [this gs]
       (boolean
        (or (identical? this gs)
            (when (instance? SciRecord gs)
              (and (identical? rec-name (.-rec-name ^SciRecord gs))
                   (= ext-map (.-ext-map ^SciRecord gs)))))))
     (containsKey [_this k]
       (.containsKey ^clojure.lang.IPersistentMap ext-map k))
     (entryAt [_this k]
       (.entryAt ^clojure.lang.IPersistentMap ext-map k))
     (seq [_this] (.seq ^clojure.lang.IPersistentMap ext-map))
     (iterator [_this]
       (clojure.lang.RT/iter ext-map))
     (assoc [_this k v]
       (SciRecord. rec-name type basis-fields type-meta (assoc ext-map k v) 0 0))
     (without [_this k]
       (if (contains? basis-fields k)
         (dissoc ext-map k)
         (SciRecord. rec-name type basis-fields type-meta (dissoc ext-map k) 0 0)))

     java.util.Map
     java.io.Serializable
     (size [_this]
       (.size ^java.util.Map ext-map))
     (isEmpty [_this]
       (.isEmpty ^java.util.Map ext-map))
     (containsValue [_this v]
       (.containsValue ^java.util.Map ext-map v))
     (get [_this k]
       (.get ^java.util.Map ext-map k))
     (put [_this _k _v]
       (throw (UnsupportedOperationException.)))
     (remove [_this _k]
       (throw (UnsupportedOperationException.)))
     (putAll [_this _m]
       (throw (UnsupportedOperationException.)))
     (clear [_this]
       (throw (UnsupportedOperationException.)))
     (keySet [_this]
       (.keySet ^java.util.Map ext-map))
     (values [_this]
       (.values ^java.util.Map ext-map))
     (entrySet [_this]
       (.entrySet ^java.util.Map ext-map))

     Object
     (toString [this]
       (types/type-call to-string :sci.impl.records/toString type this))

     SciPrintMethod
     (-sci-print-method [this w]
       (if-let [rv type-meta]
         (let [m (meta rv)]
           (if-let [pm (:sci.impl/print-method m)]
             (pm this w)
             (.write ^java.io.Writer w ^String (clojure-str this))))
         (.write ^java.io.Writer w ^String (clojure-str this))))

     sci.impl.types/SciTypeInstance
     (-get-type [_]
       type)

     clojure.lang.IFn
     (invoke [this] (types/type-call types/sci-invoke :clojure.lang/invoke type this))
     (invoke [this a] (types/type-call types/sci-invoke :clojure.lang/invoke type this a))
     (invoke [this a b] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b))
     (invoke [this a b c] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c))
     (invoke [this a b c d] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d))
     (invoke [this a b c d e] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e))
     (invoke [this a b c d e f] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f))
     (invoke [this a b c d e f g] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g))
     (invoke [this a b c d e f g h] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h))
     (invoke [this a b c d e f g h i] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i))
     (invoke [this a b c d e f g h i j] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j))
     (invoke [this a b c d e f g h i j k] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k))
     (invoke [this a b c d e f g h i j k l] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l))
     (invoke [this a b c d e f g h i j k l m] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l m))
     (invoke [this a b c d e f g h i j k l m n] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l m n))
     (invoke [this a b c d e f g h i j k l m n o] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l m n o))
     (invoke [this a b c d e f g h i j k l m n o p] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l m n o p))
     (invoke [this a b c d e f g h i j k l m n o p q] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l m n o p q))
     (invoke [this a b c d e f g h i j k l m n o p q r] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l m n o p q r))
     (invoke [this a b c d e f g h i j k l m n o p q r s] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l m n o p q r s))
     (invoke [this a b c d e f g h i j k l m n o p q r s t] (types/type-call types/sci-invoke :clojure.lang/invoke type this a b c d e f g h i j k l m n o p q r s t))
     (applyTo [this args] (types/type-call types/sci-apply-to :clojure.lang/applyTo type this args))))

;; See https://github.com/clojure/clojurescript/blob/9562ae11422243e0648a12c39e7c990ef3f94260/src/main/clojure/cljs/core.cljc#L1804
#?(:cljs (declare clone-record*))

#?(:cljs
   (deftype SciRecord [rec-name
                       type
                       basis-fields
                       type-meta ext-map
                       ^:mutable my_hash]
     IRecord ;; marker interface

     ICloneable
     (-clone [this]
       (clone-record* this ext-map my_hash))

     IHash
     (-hash [_]
       (let [hq my_hash]
         (if (not (nil? hq))
           (let [type-hash (hash (-> rec-name munge str))
                 h (bit-xor type-hash (hash-unordered-coll ext-map))]
             (set! my_hash h)
             h)
           hq)))

     IEquiv
     (-equiv [this other]
       (and (some? other)
            (identical? (.-constructor this)
                        (.-constructor other))
            (= rec-name (.-rec-name ^SciRecord other))
            (= (.-ext-map this) (.-ext-map ^SciRecord other))))

     IMeta
     (-meta [_]
       (meta ext-map))

     IWithMeta
     (-with-meta [this m]
       (clone-record* this (with-meta ext-map m) my_hash))

     ILookup
     (-lookup [_ k]
       (-lookup ext-map k))
     (-lookup [_ k else]
       (-lookup ext-map k else))

     ICounted
     (-count [_]
       (count ext-map))

     ICollection
     (-conj [this entry]
       (if (vector? entry)
         (-assoc this (-nth entry 0) (-nth entry 1))
         (reduce -conj
                 this
                 entry)))

     IAssociative
     (-contains-key? [_ k]
       (-contains-key? ext-map k))
     (-assoc [this k v]
       (clone-record* this (assoc ext-map k v) nil))

     IMap
     (-dissoc [this k]
       (if (contains? basis-fields k)
         (dissoc ext-map k)
         (clone-record* this (dissoc ext-map k) nil)))

     ISeqable
     (-seq [_]
       (-seq ext-map))

     IIterable
     (-iterator [_]
       (-iterator ext-map))

     IPrintWithWriter
     ;; see https://www.mail-archive.com/clojure@googlegroups.com/msg99560.html
     (-pr-writer [this w opts]
       (types/sci-pr-writer this w opts))

     IKVReduce
     (-kv-reduce [this f init]
       (reduce (fn [ret [k v]]
                 (f ret k v)) init this))

     sci.impl.types/SciTypeInstance
     (-get-type [_]
       type)

     IFn
     (-invoke [this] (types/sci-invoke this))
     (-invoke [this a] (types/sci-invoke this a))
     (-invoke [this a b] (types/sci-invoke this a b))
     (-invoke [this a b c] (types/sci-invoke this a b c))
     (-invoke [this a b c d] (types/sci-invoke this a b c d))
     (-invoke [this a b c d e] (types/sci-invoke this a b c d e))
     (-invoke [this a b c d e f] (types/sci-invoke this a b c d e f))
     (-invoke [this a b c d e f g] (types/sci-invoke this a b c d e f g))
     (-invoke [this a b c d e f g h] (types/sci-invoke this a b c d e f g h))
     (-invoke [this a b c d e f g h i] (types/sci-invoke this a b c d e f g h i))
     (-invoke [this a b c d e f g h i j] (types/sci-invoke this a b c d e f g h i j))
     (-invoke [this a b c d e f g h i j k] (types/sci-invoke this a b c d e f g h i j k))
     (-invoke [this a b c d e f g h i j k l] (types/sci-invoke this a b c d e f g h i j k l))
     (-invoke [this a b c d e f g h i j k l m] (types/sci-invoke this a b c d e f g h i j k l m))
     (-invoke [this a b c d e f g h i j k l m n] (types/sci-invoke this a b c d e f g h i j k l m n))
     (-invoke [this a b c d e f g h i j k l m n o] (types/sci-invoke this a b c d e f g h i j k l m n o))
     (-invoke [this a b c d e f g h i j k l m n o p] (types/sci-invoke this a b c d e f g h i j k l m n o p))
     (-invoke [this a b c d e f g h i j k l m n o p q] (types/sci-invoke this a b c d e f g h i j k l m n o p q))
     (-invoke [this a b c d e f g h i j k l m n o p q r] (types/sci-invoke this a b c d e f g h i j k l m n o p q r))
     (-invoke [this a b c d e f g h i j k l m n o p q r s] (types/sci-invoke this a b c d e f g h i j k l m n o p q r s))
     (-invoke [this a b c d e f g h i j k l m n o p q r s t] (types/sci-invoke this a b c d e f g h i j k l m n o p q r s t))

     Object
     (toString [this]
       (to-string this))))

#?(:clj
   (defmethod print-method SciRecord [v w]
     (-sci-print-method v w)))

#?(:cljs
   (defn clone-record*
     "Copy of record `this` with new ext-map and hash, preserving the
  prototype so native protocol slots survive assoc/dissoc/with-meta/clone."
     [^SciRecord this ext-map my-hash]
     (let [obj (js/Object.create (js/Object.getPrototypeOf this))]
       (.call SciRecord obj (.-rec-name this) (.-type this) (.-basis-fields this)
              (.-type-meta this) ext-map my-hash)
       obj)))

#?(:cljd (defn ->record-impl [rec-name type basis-fields type-meta m]
           (SciRecord. rec-name type basis-fields type-meta m nil))
   :clj  (defn ->record-impl [rec-name type basis-fields type-meta m]
           (SciRecord. rec-name type basis-fields type-meta m 0 0))
   :cljs (defn ->record-impl [rec-name type basis-fields type-meta m]
           (if-let [proto (when (instance? lang/Type type)
                            (:sci.impl/js-prototype (types/getVal type)))]
             (let [obj (js/Object.create proto)]
               (.call SciRecord obj rec-name type basis-fields type-meta m nil)
               obj)
             (SciRecord. rec-name type basis-fields type-meta m nil))))

(defn defrecord-macro
  "Macro expansion for defrecord. Emits factory fns directly (like Clojure),
   and deftype* for type creation + protocol implementations."
  [[_fname] _ record-name fields & raw-protocol-impls]
  (let [ns-name (utils/current-ns-name)
        tagged-name (symbol (str ns-name) (str record-name))
        class-name (symbol (str #?(:cljd (str/replace (str ns-name) "-" "_")
                                   :default (munge ns-name)) "." record-name))
        rec-type (list 'quote class-name)
        factory-fn-sym (symbol (str "->" record-name))
        constructor-fn-sym (symbol (str "__->" record-name "__ctor__"))
        map-factory-sym (symbol (str "map->" record-name))
        keys (mapv keyword fields)
        key-set (set keys)
        field-set (set fields)
        nil-map (zipmap (map keyword field-set) (repeat nil))
        field-map (zipmap keys fields)
        protocol-impls (utils/split-when symbol? raw-protocol-impls)
        interfaces (mapv first protocol-impls)
        method-counts (mapv #(count (rest %)) protocol-impls)
        methods (map utils/mark-method (mapcat rest protocol-impls))]
    `(do
       (declare ~constructor-fn-sym ~factory-fn-sym ~map-factory-sym)
       (deftype* ~tagged-name ~class-name ~fields
         :implements ~(with-meta interfaces {:record true
                                             :method-counts method-counts})
         ~@methods)
       (defn ~constructor-fn-sym
         (~fields
          (sci.impl.records/->record-impl ~rec-type
                                          ~record-name
                                          ~key-set
                                          ~record-name
                                          ~field-map))
         ([~@fields meta# ext#]
          (sci.impl.records/->record-impl ~rec-type
                                          ~record-name
                                          ~key-set
                                          ~record-name
                                          (cond-> ~field-map
                                            ext# (merge ext#)
                                            meta# (with-meta meta#)))))
       (defn ~(with-meta factory-fn-sym
                {:doc (str "Positional factory function for class " class-name ".")})
         (~fields
          (sci.impl.records/->record-impl ~rec-type
                                          ~record-name
                                          ~key-set
                                          ~record-name
                                          ~field-map)))
       (defn ~(with-meta map-factory-sym
                {:doc (str "Factory function for class " class-name ", taking a map of keywords to field values.")})
         [m#]
         (sci.impl.records/->record-impl ~rec-type
                                         ~record-name
                                         ~key-set
                                         ~record-name
                                         (merge '~nil-map m#)))
       ~(list 'import (list (symbol (str ns-name)) record-name)))))

(defn resolve-record-or-protocol-class
  "A record class is represented by a symbol with metadata (currently). This is only an implementation detail.
   A protocol is represented by a map with :ns, :methods and optionally :class. This is also an implementation detail."
  ;; TODO: we should probably use munging here for namespaces with hyphens in them.
  ([ctx sym]
   (let [sym-str (str sym)
         last-dot (str/last-index-of sym-str ".")
         class-name (if last-dot
                      (subs sym-str (inc last-dot) (count sym-str))
                      sym-str)
         namespace (if last-dot
                     (symbol (subs sym-str 0 last-dot))
                     (utils/current-ns-name))]
     (resolve-record-or-protocol-class ctx namespace (symbol class-name))))
  ([ctx package class]
   (let [namespace (-> package str (str/replace "_" "-") symbol)]
     (when-let [sci-var (let [ns (get-in @(:env ctx) [:namespaces namespace])]
                          (or (get (:types ns) class)
                              (get ns class)))]
       (if (utils/var? sci-var)
         @sci-var
         sci-var)))))

(defn resolve-record-class
  [ctx class-sym]
  (when-let [x (resolve-record-or-protocol-class ctx class-sym)]
    (when (utils/sci-type? x) x)))
