(ns sci.impl.host-protocols
  {:no-doc true}
  (:refer-clojure :exclude [satisfies?])
  (:require
   [sci.impl.types :as types]
   [sci.lang])
  (:import
   [sci.impl.types ICustomType SciTypeInstance]))

(set! *warn-on-reflection* true)

(defn protocol?
  "Returns true if x is the value of a Clojure protocol var."
  [x]
  ;; a keyword lookup in a sorted map with other keys can throw
  (and (map? x) (not (sorted? x)) (contains? x :sigs) (var? (:var x))))

(defn related-protocol
  "Returns the var of the Clojure protocol that clojure-var holds or is a method var of, or nil if clojure-var is another var, such as a SCI var."
  [clojure-var]
  (when (and (var? clojure-var) (.isBound ^clojure.lang.Var clojure-var))
    (let [method-of (:protocol (meta clojure-var))]
      (cond (protocol? @clojure-var) (:var @clojure-var)
            (and (var? method-of)
                 (protocol? @method-of)
                 (contains? (:method-builders @method-of) clojure-var))
            (:var @method-of)))))

(defn- sci-impls
  "Returns the methods with which the SCI type or reify of x implements the protocol in protocol-var, or nil if it does not implement it.
  The keys are keywords for a SCI type and symbols for a reify."
  [protocol-var x]
  (cond
    (instance? SciTypeInstance x)
    (get (:sci.impl/host-impls (meta (types/-get-type x))) protocol-var)
    (instance? ICustomType x)
    (when (some #(identical? protocol-var (:sci.impl/host-protocol %))
                (types/getProtocols x))
      (or (types/getMethods x) {}))))

(defn- in-body?
  "Returns true if x is a reify, or an instance of a SCI type that implements the protocol in protocol-var in its body."
  [protocol-var x]
  (or (not (instance? SciTypeInstance x))
      (contains? (:sci.impl/inline-host-protocols (meta (types/-get-type x))) protocol-var)))

(defn- no-impl [protocol-var method-key x]
  (throw (IllegalArgumentException.
          (str "No implementation of method: " method-key
               " of protocol: " protocol-var
               " found for class: " (types/type-impl x)))))

(defn- calling
  "Returns a fn that calls the fn that find-method returns for its first argument."
  [find-method]
  (fn
    ([this] ((find-method this) this))
    ([this a] ((find-method this) this a))
    ([this a b] ((find-method this) this a b))
    ([this a b c] ((find-method this) this a b c))
    ([this a b c & args] (apply (find-method this) this a b c args))))

(def ^:private meta-fns (atom {}))

(defn- meta-fn
  "Returns the fn that the metadata of a SCI instance holds for method-var, the var of a Clojure protocol method.
  It calls the implementation of the SCI type or reify of its first argument.
  For other objects it calls the implementation of the class."
  [method-var]
  (or (get @meta-fns method-var)
      (let [protocol-var (:protocol (meta method-var))
            method-sym (:name (meta method-var))
            method-key (keyword method-sym)
            f (calling (fn [x]
                         (or (if-let [impls (sci-impls protocol-var x)]
                               (or (get impls method-key) (get impls method-sym))
                               (find-protocol-method @protocol-var method-key x))
                             (no-impl protocol-var method-key x))))]
        (get (swap! meta-fns #(if (contains? % method-var) % (assoc % method-var f)))
             method-var))))

(defn method-fn
  "Returns a fn that calls the implementation of a SCI type or reify for method-var, the var of a Clojure protocol method.
  An implementation in the body of a type or reify goes first, then one in the metadata of the object if the protocol sets :extend-via-metadata, then one added with extend.
  For other objects it calls the current value of method-var."
  [method-var]
  (let [protocol-var (:protocol (meta method-var))
        method-sym (:name (meta method-var))
        method-key (keyword method-sym)
        via-metadata (:extend-via-metadata @protocol-var)
        meta-key (symbol method-var)
        generated (when via-metadata (meta-fn method-var))]
    (calling (fn [x]
               (if-let [impls (sci-impls protocol-var x)]
                 (or (when (and via-metadata (not (in-body? protocol-var x)))
                       (let [f (get (meta x) meta-key)]
                         (when-not (identical? f generated) f)))
                     (get impls method-key)
                     (get impls method-sym)
                     (no-impl protocol-var method-key x))
                 @method-var)))))

(defn protocol-entry
  "Returns the map that represents the Clojure protocol in protocol-var in SCI.
  sci-ns is the SCI namespace it is copied to."
  [protocol-var sci-ns]
  (assoc @protocol-var
         :name (symbol protocol-var)
         :ns sci-ns
         :methods #{}
         :sci.impl/host-protocol protocol-var))

(defn- directly-implements? [protocol-var t]
  (contains? (:sci.impl/inline-host-protocols (meta t)) protocol-var))

(defn- host-meta
  "Returns the metadata with which an object implements each method of the Clojure protocol in protocol-var, or nil if the protocol does not set :extend-via-metadata."
  [protocol-var]
  (when (:extend-via-metadata @protocol-var)
    (into {}
          (map (fn [method-var] [(symbol method-var) (meta-fn method-var)]))
          (keys (:method-builders @protocol-var)))))

(defn- with-host-meta-keys
  "Returns type-meta, the metadata of a SCI type, with the maps that sci.impl.types/with-host-meta reads."
  [type-meta]
  (let [in-body (:sci.impl/inline-host-protocols type-meta)
        host-metas (fn [in-body?]
                     (not-empty
                      (into {}
                            (comp (filter #(= in-body? (contains? in-body %)))
                                  (mapcat host-meta))
                            (keys (:sci.impl/host-impls type-meta)))))
        body (host-metas true)
        extended (host-metas false)]
    (assoc type-meta
           :sci.impl/host-meta-body body
           :sci.impl/host-meta-extend extended
           :sci.impl/host-meta (not-empty (merge extended body)))))

(defn reify-meta
  "Returns m with the metadata with which a reify implements the copied Clojure protocols in protocols that set :extend-via-metadata."
  [protocols m]
  (reduce (fn [m protocol]
            (if-let [protocol-var (:sci.impl/host-protocol protocol)]
              (merge m (host-meta protocol-var))
              m))
          m
          protocols))

(defn with-meta*
  "Returns obj with metadata m.
  A reify keeps the metadata with which it implements Clojure protocols that set :extend-via-metadata."
  [obj m]
  (if (instance? ICustomType obj)
    (with-meta obj (reify-meta (types/getProtocols obj) m))
    (with-meta obj m)))

(defn -implement!
  "Records impls, a map of method keyword to fn, as the implementation of protocol in the body of SCI type t."
  [t protocol impls]
  (let [protocol-var (:sci.impl/host-protocol protocol)]
    (alter-meta! t #(-> %
                        (update :sci.impl/inline-host-protocols (fnil conj #{}) protocol-var)
                        (update-in [:sci.impl/host-impls protocol-var] merge impls)
                        with-host-meta-keys))
    nil))

(defn -extend!
  "Extends a copied Clojure protocol to SCI type t with impls, a map of method keyword to fn.
  Throws if t is not a SCI type or implements protocol in its body."
  [t protocol impls]
  (let [protocol-var (:sci.impl/host-protocol protocol)]
    (when-not (instance? sci.lang.Type t)
      (throw (IllegalArgumentException.
              (str "Protocol " (:name protocol)
                   " can only be extended to types created with deftype or defrecord in SCI, found: "
                   (pr-str t)))))
    (when (directly-implements? protocol-var t)
      (throw (IllegalArgumentException.
              (str t " already directly implements protocol: " (:name protocol)))))
    (alter-meta! t #(-> %
                        (assoc-in [:sci.impl/host-impls protocol-var] (or impls {}))
                        with-host-meta-keys))
    nil))

(defn satisfies?
  "Returns true if x satisfies protocol, the value of a Clojure protocol var or of its copy.
  Throws if protocol is another value."
  [protocol x]
  (when-not (protocol? protocol)
    (throw (IllegalArgumentException. (str "Not a Clojure protocol: " (pr-str protocol)))))
  (let [protocol-var (:var protocol)]
    (boolean (or (sci-impls protocol-var x)
                 (find-protocol-impl @protocol-var x)))))

(defn satisfies-host?
  "Returns true if x satisfies protocol, a copied Clojure protocol."
  [protocol x]
  (satisfies? protocol x))

(defn extends-host?
  "Returns true if atype, a SCI type or a class, extends protocol, a copied Clojure protocol."
  [protocol atype]
  (let [protocol-var (:sci.impl/host-protocol protocol)]
    (if (instance? sci.lang.Type atype)
      (contains? (:sci.impl/host-impls (meta atype)) protocol-var)
      (clojure.core/extends? @protocol-var atype))))

(defn implements-host?
  "Returns true if x is an instance of a type that implements protocol, a copied Clojure protocol, in its body."
  [protocol x]
  (let [protocol-var (:sci.impl/host-protocol protocol)]
    (cond
      (instance? SciTypeInstance x)
      (directly-implements? protocol-var (types/-get-type x))
      (instance? ICustomType x) (some? (sci-impls protocol-var x))
      :else (instance? (:on-interface @protocol-var) x))))
