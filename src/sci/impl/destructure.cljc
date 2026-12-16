(ns sci.impl.destructure
  "Destructure function, adapted from Clojure and ClojureScript."
  {:no-doc true}
  (:refer-clojure :exclude [destructure])
  (:require [clojure.string :as str]))

;; destvec* and destmap* track clojure/clojure core.clj at 33fb064d (2026-10-27).
;; Diff against that when syncing.

(defn- destructure-error [msg]
  (throw #?(:cljs (new js/Error msg)
            :default (new Exception msg))))

;; Emitted as symbols rather than as embedded values. clojure.core/req! and
;; clojure.core/some-vals only exist in sci's own clojure.core, not necessarily
;; in the host, and sci resolves a clojure.core/ prefix on every dialect.
(def ^:private req!-sym 'clojure.core/req!)
(def ^:private some-vals-sym 'clojure.core/some-vals)
(def ^:private merge-sym 'clojure.core/merge)
(def ^:private select-keys-sym 'clojure.core/select-keys)
(def ^:private when-let-sym 'clojure.core/when-let)
(def ^:private new-object-form #?(:cljs '(clojure.core/js-obj) :cljd '(clojure.core/volatile! nil) :default '(new Object)))

(defn- destvec*
  [pb bvec b val loc]
  (let [gvec (gensym "vec__")
        gseq (gensym "seq__")
        gfirst (gensym "first__")
        has-rest (some #{'&} b)]
    (loop [ret (let [ret (conj bvec gvec val)]
                 (if has-rest
                   (conj ret gseq (list seq gvec))
                   ret))
           n 0
           bs b
           seen-rest? false]
      (if (seq bs)
        (let [firstb (first bs)]
          (cond
            (= firstb '&) (recur (pb ret (second bs) gseq)
                                 n
                                 (nnext bs)
                                 true)
            (= firstb :as) (pb ret (second bs) gvec)
            :else (if seen-rest?
                    (destructure-error "Unsupported binding form, only :as can follow & parameter")
                    (recur (pb (if has-rest
                                 (conj ret
                                       gfirst `(~first ~gseq)
                                       gseq `(~next ~gseq))
                                 ret)
                               firstb
                               (if has-rest
                                 gfirst
                                 (cond-> (list nth gvec n nil)
                                   loc (with-meta loc))))
                           (inc n)
                           (next bs)
                           seen-rest?))))
        ret))))

(defn- destmap*
  [pb bvec b v]
  (let [gmap (gensym "map__")
        gtemp (gensym "temp__")
        defaults (:or b)
        b (dissoc b :defaults)
        select (:select b)
        all (:all b)
        excess (:excess b)
        missing (:missing b)
        gnotfound (when missing (gensym "notfound__"))
        gnotfound? (when missing (gensym "notfound?__"))
        ;; PATCH: hoist :or defaults only for :select/:all, clojure/clojure 208443ae breaks siblings
        new-or-code (and defaults (or select all))
        gdefaults (when new-or-code (zipmap (keys defaults) (repeatedly #(gensym "default__"))))
        defexpr (fn [k] (if gdefaults (gdefaults k) (defaults k)))
        xf (fn [mk]
             (let [mkns (namespace mk)
                   mkn (name mk)]
               (cond (str/starts-with? mkn "keys") #(keyword (or (namespace %) mkns) (name %))
                     (str/starts-with? mkn "syms") #(list 'quote (symbol (or (namespace %) mkns) (name %)))
                     (str/starts-with? mkn "strs") str
                     :else (destructure-error (str "Unsupported map directive: " mk)))))
        xfk (fn [mk]
              (let [mkns (namespace mk)
                    mkn (name mk)]
                (if (and (str/starts-with? mkn "keys") mkns)
                  #(if (keyword? %)
                     (keyword (or (namespace %) mkns) (name %))
                     %)
                  identity)))
        ret (reduce (fn [ret e]
                      (conj ret (val e) (defaults (key e))))
                    bvec gdefaults)
        ret (-> ret (conj gmap) (conj v)
                (conj gmap)
                (conj (list 'if (list seq? gmap)
                            `(clojure.core/seq-to-map-for-destructuring ~gmap)
                            gmap))
                ((fn [ret]
                   (if (:as b)
                     (conj ret (:as b) gmap)
                     ret))))
        ret (if missing
              (conj ret
                    missing nil
                    gnotfound new-object-form)
              ret)
        bes (dissoc b :as :or :select :all :excess :missing)
        localize (fn [bb] (if #?(:cljd (satisfies? INamed bb)
                                 :clj  (instance? clojure.lang.Named bb)
                                 :cljs (implements? INamed bb))
                            (with-meta (symbol nil (name bb)) (meta bb))
                            bb))
        push1 (fn [ret bb bk req?]
                (let [local (localize bb)
                      local-default? (contains? defaults local)
                      key-default? (contains? defaults bk)
                      bv (if (or local-default? key-default?)
                           (if (and local-default? key-default?)
                             (destructure-error
                              (str "Multiple :or defaults for same key: " bk " '" local "'"))
                             (if req?
                               (destructure-error
                                (str "Can't supply default value for required key: " bk))
                               (list `get gmap bk (defexpr (if local-default? local bk)))))
                           (if req?
                             (if missing
                               (list `get gmap bk gnotfound)
                               (list req!-sym gmap bk))
                             (list `get gmap bk)))
                      ident? (or (keyword? bb) (symbol? bb))]
                  (if (and req? missing)
                    (let [ret
                          (conj ret
                                gtemp bv
                                gnotfound? `(identical? ~gtemp ~gnotfound)
                                missing `(if ~gnotfound? (assoc ~missing ~bk nil) ~missing)
                                (if ident? local gtemp) `(when-not ~gnotfound? ~gtemp))]
                      (if ident? ret (pb ret bb gtemp)))
                    (if ident?
                      (-> ret (conj local bv))
                      (pb ret bb bv)))))
        retsel
        (loop [ret ret, sel #{}, bes (seq bes), b->k {}, subs nil, suba nil, subexcess nil, submissing nil]
          (if (seq bes)
            (let [be (first bes), bb (key be), bk (val be)]
              (if (keyword? bb)
                (if (= :req! bb)
                  (let [bes (reduce conj (next bes)
                                    (map #(first {(vary-meta (key %) assoc ::impl-detail-42 true) (val %)})
                                         bk))]
                    (recur ret sel bes b->k subs suba subexcess submissing))
                  (let [dir bb
                        tr (xf bb)
                        trk (xfk bb)
                        req? (str/ends-with? (name bb) "!")
                        retsel
                        (loop [ret ret, sel sel, bbs (seq bk), preamp? true, b->k b->k]
                          (if (seq bbs)
                            (let [bb (first bbs)]
                              (if (= bb '&)
                                (if preamp?
                                  (recur ret sel (next bbs) false b->k)
                                  (destructure-error (str "& can only appear once in " dir)))
                                (let [_ (when (and (not preamp?) (symbol? bb))
                                          (destructure-error
                                           (str "'" bb "' - binding symbols can only appear before '&', use keys after")))
                                      bk (if preamp? (tr bb) (trk bb))]
                                  (recur (if (or preamp? req?)
                                           (push1 ret (if preamp? bb gtemp) bk req?)
                                           ret)
                                         (conj sel bk)
                                         (next bbs) preamp?
                                         (if preamp? (assoc b->k (localize bb) bk) b->k)))))
                            {:ret ret, :sel sel, :b->k b->k}))]
                    (recur (:ret retsel) (:sel retsel) (next bes) (:b->k retsel) subs suba subexcess submissing)))
                (let [req? (-> bb meta ::impl-detail-42)
                      subsel? (and select (map? bb))
                      bb (if (or (not subsel?) (:select bb))
                           bb
                           (assoc bb :select (gensym "select__")))
                      subs (if subsel? (assoc subs bk (:select bb)) subs)
                      suball? (and all (map? bb))
                      bb (if (or (not suball?) (:all bb))
                           bb
                           (assoc bb :all (gensym "all__")))
                      suba (if suball? (assoc suba bk (:all bb)) suba)
                      subexcess? (and excess (map? bb))
                      bb (if (or (not subexcess?) (:excess bb))
                           bb
                           (assoc bb :excess (gensym "excess__")))
                      subexcess (if subexcess? (assoc subexcess bk (:excess bb)) subexcess)
                      submissing? (and missing (map? bb))
                      bb (if (or (not submissing?) (:missing bb))
                           bb
                           (assoc bb :missing (gensym "missing__")))
                      submissing (if submissing? (assoc submissing bk (:missing bb)) submissing)
                      b->k (if (symbol? bb) (assoc b->k bb bk) b->k)]
                  (recur (push1 ret bb bk req?) (conj sel bk) (next bes) b->k subs suba subexcess submissing))))
            {:ret ret, :sel sel, :b->k b->k, :subs subs, :suba suba, :subexcess subexcess, :submissing submissing}))
        ret (:ret retsel), sel (vec (:sel retsel)), b->k (:b->k retsel)
        bk #(if (symbol? %)
              (let [bk (b->k %)]
                (when (and new-or-code (not bk))
                  (destructure-error (str "symbol " % " in :or does not refer to a binding")))
                bk)
              %)
        dm (when defaults (zipmap (map bk (keys gdefaults)) (vals gdefaults)))
        _ (and new-or-code (not= (count (select-keys dm sel)) (count defaults))
               (destructure-error (str "keys "
                                       (apply disj (set (keys dm)) sel)
                                       " appear only in :or")))
        dm (if (empty? dm) nil dm)
        merged (fn [subs]
                 (list merge-sym dm gmap (list some-vals-sym subs)))
        ret (if select
              (let [mm (gensym "mm__")]
                (conj ret select
                      (list when-let-sym [mm (merged (:subs retsel))]
                            (list select-keys-sym mm sel))))
              ret)
        ret (if all
              (conj ret all (merged (:suba retsel)))
              ret)
        ret (if excess
              (conj ret excess
                    `(~merge-sym (not-empty (apply dissoc ~gmap ~sel)) (~some-vals-sym ~(:subexcess retsel))))
              ret)
        ret (if missing
              (conj ret missing
                    (list merge-sym missing (list some-vals-sym (:submissing retsel))))
              ret)]
    ret))

(defn- simple-bindings? [bindings]
  (when (vector? bindings)
    (let [n (count bindings)]
      (loop [i 0]
        (if (< (inc i) n)
          (and (symbol? (nth bindings i)) (recur (+ i 2)))
          true)))))

(defn destructure* [bindings loc]
  ;; let and loop always pass a vector, checked by index before anything is allocated.
  ;; Like partition, simple-bindings? ignores a trailing odd element.
  (if (simple-bindings? bindings)
    bindings
    (let [bents (partition 2 bindings)
          pb (fn pb [bvec b v]
               (cond
                 (symbol? b) (-> bvec (conj (if (namespace b)
                                              (symbol (name b)) b)) (conj v))
                 (keyword? b) (-> bvec (conj (symbol (name b))) (conj v))
                 (vector? b) (destvec* pb bvec b v loc)
                 (map? b) (destmap* pb bvec b v)
                 :else (destructure-error (str "Unsupported binding form: " b))))
          process-entry (fn [bvec b] (pb bvec (first b) (second b)))]
      (cond
        ;; A non-vector only comes from a direct call to clojure.core/destructure.
        (and (not (vector? bindings)) (every? symbol? (map first bents))) bindings
        :else (if-let [kwbs (seq (filter #(keyword? (first %)) bents))]
                (destructure-error (str "Unsupported binding key: " (ffirst kwbs)))
                (reduce process-entry [] bents))))))

(defn destructure
  ([b] (destructure b nil))
  ([b loc]
   (destructure* b loc)))
