(ns sci.impl.host-protocols
  {:no-doc true}
  (:require
   [sci.impl.deftype]
   [sci.impl.records]
   [sci.impl.types :as types])
  (:import
   [sci.impl.deftype SciType]
   [sci.impl.records SciRecord]
   [sci.impl.types ICustomType SciTypeInstance]))

(set! *warn-on-reflection* true)

(defn protocol?
  "Returns true if x is the value of a Clojure protocol var."
  [x]
  ;; a keyword lookup in a sorted map with other keys can throw
  (and (map? x) (not (sorted? x)) (contains? x :sigs) (var? (:var x))))

(defn related-protocol
  "Returns the var of the Clojure protocol that clojure-var holds or is a method of, or nil if clojure-var is another var, such as a SCI var."
  [clojure-var]
  (when (and (var? clojure-var) (.isBound ^clojure.lang.Var clojure-var))
    (let [method-of (:protocol (meta clojure-var))]
      (cond (protocol? @clojure-var) (:var @clojure-var)
            (and (var? method-of) (protocol? @method-of)) (:var @method-of)))))

(defn- sci-instance? [x]
  (or (instance? SciTypeInstance x)
      (instance? ICustomType x)))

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

(def ^:private bridge-classes [SciRecord SciType ICustomType])

(defn- without-bridges [impls]
  (reduce (fn [impls c]
            (let [impl (get impls c)]
              (if (::bridge impl)
                (if-let [prior (::prior impl)]
                  (assoc impls c prior)
                  (dissoc impls c))
                impls)))
          impls
          bridge-classes))

(defn- host-impl
  "Returns what clojure.core/find-protocol-impl returns for x without the bridges, or nil if the Clojure runtime does not support it."
  [protocol-var x]
  (let [protocol @protocol-var]
    ;; Jolt has neither :on-interface nor find-protocol-impl
    (when (:on-interface protocol)
      (find-protocol-impl (update protocol :impls without-bridges) x))))

(defn- no-impl [protocol-var method-key x]
  (throw (IllegalArgumentException.
          (str "No implementation of method: " method-key
               " of protocol: " protocol-var
               " found for class: " (types/type-impl x)))))

(defn- cached-host-impl
  "Returns the same as host-impl.
  cache is an atom with a pair of the :impls of the protocol and a map of class to result."
  [protocol-var cache x]
  (let [impls (:impls @protocol-var)
        c (class x)
        cached @cache]
    (or (when (identical? impls (nth cached 0))
          (get (nth cached 1) c))
        (when-let [impl (host-impl protocol-var x)]
          (swap! cache (fn [cached]
                         [impls (assoc (when (identical? impls (nth cached 0))
                                         (nth cached 1))
                                       c impl)]))
          impl))))

(defn- bridge-method [protocol-var cache method-key]
  (let [method-sym (symbol (name method-key))
        find-method (fn [x]
                      (or (if-let [impls (sci-impls protocol-var x)]
                            (or (get impls method-key)
                                (get impls method-sym))
                            (get (cached-host-impl protocol-var cache x) method-key))
                          (no-impl protocol-var method-key x)))]
    (fn
      ([this] ((find-method this) this))
      ([this a] ((find-method this) this a))
      ([this a b] ((find-method this) this a b))
      ([this a b c] ((find-method this) this a b c))
      ([this a b c & args]
       (apply (find-method this) this a b c args)))))

(defn install-bridge!
  "Extends the Clojure protocol in protocol-var to the classes of SCI type instances, unless already done.
  Each method calls the implementation of the SCI type, or the one Clojure would call without the extension."
  [protocol-var]
  (locking protocol-var
    (doseq [c bridge-classes
            :let [prior (get-in @protocol-var [:impls c])
                  cache (atom [nil nil])]
            :when (not (::bridge prior))]
      (extend c @protocol-var
              (into {::bridge true ::prior prior}
                    (map (fn [k] [k (bridge-method protocol-var cache k)]))
                    (keys (:sigs @protocol-var)))))))

(defn method-fn
  "Returns a fn that calls the current value of method-var, the var of a Clojure protocol method.
  clojure.core/extend replaces that value."
  [method-var]
  (fn
    ([this] (@method-var this))
    ([this a] (@method-var this a))
    ([this a b] (@method-var this a b))
    ([this a b c] (@method-var this a b c))
    ([this a b c & args] (apply @method-var this a b c args))))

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

(defn -implement!
  "Records impls, a map of method keyword to fn, as the implementation of protocol in the body of SCI type t."
  [t protocol impls]
  (let [protocol-var (:sci.impl/host-protocol protocol)]
    (alter-meta! t #(-> %
                        (update :sci.impl/inline-host-protocols (fnil conj #{}) protocol-var)
                        (update-in [:sci.impl/host-impls protocol-var] merge impls)))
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
    (alter-meta! t assoc-in [:sci.impl/host-impls protocol-var] (or impls {}))
    nil))

(defn satisfies-host?
  "Returns true if x satisfies protocol, a copied Clojure protocol."
  [protocol x]
  (let [protocol-var (:sci.impl/host-protocol protocol)]
    (if (sci-instance? x)
      (boolean (or (sci-impls protocol-var x)
                   (host-impl protocol-var x)))
      (clojure.core/satisfies? @protocol-var x))))

(defn extends-host?
  "Returns true if atype, a SCI type or a class, extends protocol, a copied Clojure protocol."
  [protocol atype]
  (let [protocol-var (:sci.impl/host-protocol protocol)]
    (if (instance? sci.lang.Type atype)
      (contains? (:sci.impl/host-impls (meta atype)) protocol-var)
      (clojure.core/extends? (update @protocol-var :impls without-bridges) atype))))

(defn implements-host?
  "Returns true if x is an instance of a type that implements protocol, a copied Clojure protocol, in its body."
  [protocol x]
  (let [protocol-var (:sci.impl/host-protocol protocol)]
    (cond
      (instance? SciTypeInstance x)
      (directly-implements? protocol-var (types/-get-type x))
      (instance? ICustomType x) (some? (sci-impls protocol-var x))
      :else (if-let [c (:on-interface @protocol-var)]
              (instance? c x)
              false))))
