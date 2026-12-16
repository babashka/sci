(ns sci.interop-test
  (:require
   #?(:clj [clojure.java.io :as io])
   #?(:clj [clojure.stacktrace])
   [clojure.string :as str]
   [clojure.test :as test :refer [are deftest is testing #?(:cljs async)]]
   [sci.core :as sci]
   #?(:clj [sci.impl.reflector :as reflector])
   [sci.test-utils :as tu]
   #?(:cljs [goog.object :as gobj]))
  #?(:clj (:import PublicFields)))

(defn eval* [expr]
  (tu/eval* expr {}))

#?(:clj
   (deftest instance-method-config-cache-test
     (testing "polymorphic call site stays correct with a closed class elsewhere"
       (is (= ["a" "1" "2.0"]
              (sci/eval-string
               "(mapv #(.toString %) [\"a\" 1 2.0])"
               {:classes {:allow :all
                          'java.io.File {:class java.io.File :closed true
                                         :instance-methods {'getName true}}}}))))
     (testing "override applies on every iteration"
       (is (= 5 (sci/eval-string
                 "(loop [i 0 n 0] (if (< i 5) (recur (inc i) (if (= :ov (.toString \"x\")) (inc n) n)) n))"
                 {:classes {'java.lang.String {:class String
                                               :instance-methods {'toString (fn [_] :ov)}}}}))))
     (testing "merge-opts tightening takes effect on already-analyzed code"
       (let [ctx (sci/init {:classes {:allow :all 'java.lang.String {:class String}}})]
         (sci/eval-string* ctx "(defn f [] (.length \"abc\"))")
         (is (= 3 (sci/eval-string* ctx "(f)")))
         (sci/merge-opts ctx {:classes {'java.lang.String {:class String :closed true}}})
         (is (thrown-with-msg? Exception #"Method length on class java.lang.String not allowed"
                               (sci/eval-string* ctx "(f)")))))
     (testing "public-class result is cached per runtime class, polymorphic site stays correct"
       (let [opts {:classes {'java.lang.CharSequence {:class CharSequence}
                             'java.lang.Number {:class Number}
                             :public-class (fn [v] (cond (instance? CharSequence v) CharSequence
                                                         (instance? Number v) Number))}}
             sb (StringBuilder. "abcd")]
         (is (= ["abcd" "5" "abcd" "5"]
                (sci/eval-string "(mapv #(.toString %) [sb 5 sb 5])"
                                 (assoc opts :namespaces {'user {'sb sb}}))))))))

#?(:clj
   (deftest instance-methods
     (is (= 3 (eval* "(.length \"foo\")")))
     (testing "calling instance methods on unconfigured classes is not allowed"
       (is (thrown-with-msg? Exception #"getName.*Class.*allowed"
                             (eval* "(-> \"foo\" .getClass .getName)"))))
     (is (= "hii" (eval* "(def x \"foo\") (-> x (.replace \\o \\i) (.replace \"f\" \"h\"))")))
     (is (false? (eval* "(. \"foo\" isEmpty)")))
     (is (= "fbb" (eval* "(. \"foo\" replace \"o\" \"b\")")))
     (testing "error on type hint with unknown class"
       (is (thrown-with-msg? Exception #"Foo"
                             (eval* "(let [^Foo x ^Foo {}] (.foo x))"))))
     (testing "can get the name of arbitrary class by type hinting it as Object"
       (when-not tu/native?
         (is (= "clojure.core$int_QMARK_" (tu/eval* "(defn foo [^Object x] (.getClass x)) (.getName (foo int?))"
                                                    {:classes {'java.lang.Class Class}})))))
     (testing "^Object hint reflects getMessage on the runtime class"
       (is (= "y" (eval* "(let [^Object e (ex-info \"y\" {})] (.getMessage e))"))))
     (testing "^Object call site calls size on ArrayList and then HashMap"
       (when-not tu/native?
         (is (= [2 1] (tu/eval* "(let [f (fn [^Object x] (.size x))] [(f (java.util.ArrayList. [1 2])) (f (java.util.HashMap. {:a 1}))])"
                                {:classes {:allow :all 'java.util.ArrayList java.util.ArrayList 'java.util.HashMap java.util.HashMap}})))))
     (testing "resolve target class at analysis time"
       (is (= "message" (eval* "
(ns foo (:import [clojure.lang ExceptionInfo]))
(defn foo [e] (.getMessage ^ExceptionInfo e))
(ns bar (:require [foo]))
(foo/foo (ex-info \"message\" {}))"))))
     (testing "instance method on class object via .method syntax"
       (when-not tu/native?
         (is (= "java.lang.String" (tu/eval* "(.getName String)"
                                              {:classes {'java.lang.Class Class}})))))
     (testing "map interop"
       (when-not tu/native?
         (is (= #{:a} (tu/eval* "(.keySet {:a 1})"
                                {:classes {'java.util.Map 'java.util.Map
                                           :public-class (fn [o]
                                                           (when (instance? java.util.Map o) java.util.Map))}})))))))

#?(:clj
   (deftest instance-fields
     (is (= 3 (sci/eval-string "(.-x (PublicFields.))" {:classes {'PublicFields PublicFields}})))
     (testing "instance field override / true / :closed"
       (is (= 999 (sci/eval-string "(.-x (PublicFields.))"
                                   {:classes {'PublicFields {:class PublicFields
                                                             :instance-fields {'x (fn [_] 999)}}}})))
       (is (= 3 (sci/eval-string "(.-x (PublicFields.))"
                                 {:classes {'PublicFields {:class PublicFields
                                                           :instance-fields {:closed true 'x true}}}})))
       (is (thrown-with-msg? Exception #"Field x on .*PublicFields not allowed"
                             (sci/eval-string "(.-x (PublicFields.))"
                                              {:classes {'PublicFields {:class PublicFields :closed true}}})))
       (is (thrown-with-msg? Exception #"Field x on .*PublicFields not allowed"
                             (sci/eval-string "(.-x (PublicFields.))"
                                              {:classes {'PublicFields {:class PublicFields
                                                                        :instance-fields {:closed true}}}})))
       (testing ":instance-fields :closed does not close methods"
         (is (= "instance method"
                (sci/eval-string "(.instanceFoo (PublicFields.))"
                                 {:classes {'PublicFields {:class PublicFields
                                                           :instance-fields {:closed true}}}})))))))

#?(:clj
   (deftest static-fields-control-test
     (testing "static field override / true / :closed"
       (is (= :dude (sci/eval-string "PublicFields/staticFoo"
                                     {:classes {'PublicFields {:class PublicFields
                                                               :static-fields {'staticFoo (fn [_] :dude)}}}})))
       (is (= 32 (sci/eval-string "Integer/SIZE"
                                  {:classes {'java.lang.Integer {:class Integer
                                                                 :static-fields {:closed true 'SIZE true}}}})))
       (is (thrown-with-msg? Exception #"Field SIZE on .*Integer not allowed"
                             (sci/eval-string "Integer/SIZE"
                                              {:classes {'java.lang.Integer {:class Integer :closed true}}})))
       (is (thrown-with-msg? Exception #"Field SIZE on .*Integer not allowed"
                             (sci/eval-string "Integer/SIZE"
                                              {:classes {'java.lang.Integer {:class Integer
                                                                             :static-fields {:closed true}}}}))))))

#?(:clj
   (deftest clojure-parity-tests
     (let [classes {:classes {'PublicFields PublicFields}}]
       (doseq [expr ['(.-x (PublicFields.))
                     '(.x (PublicFields.))
                     '(. (PublicFields.) instanceFoo)
                     '(. (PublicFields.) -instanceFoo)
                     '(.instanceFoo (PublicFields.))
                     '(.-instanceFoo (PublicFields.))]]
         (testing (pr-str expr)
           (is (= (eval expr) (sci/eval-string (pr-str expr) classes)))))
       (testing "non-zero arg count doesn't find field"
         (is (thrown-with-msg? Exception #"No matching method" 
                               (sci/eval-string "(.x (PublicFields.) 1)" classes)))))
     (when-not tu/native?
       (let [classes {:classes {'clojure.lang.Ratio 'clojure.lang.Ratio}}]
         (doseq [expr ['(. 4/5 numerator)
                       '(. 4/5 -numerator)
                       '(.-numerator 4/5)
                       '(.numerator 4/5)]]
           (testing (pr-str expr)
             (is (= (eval expr) (tu/eval* (pr-str expr) classes)))))))))

#?(:clj
   (deftest static-fields
     (is (= 32 (eval* "Integer/SIZE")))
     (is (= 32 (eval* "(Integer/SIZE)")))
     (is (= 32 (eval* "(. Integer -SIZE)")))
     (is (= 32 (eval* "(. Integer SIZE)")))
     (testing "calling static field on unconfigured classes is not allowed"
       (is (thrown-with-msg? Exception #"Unable to resolve"
                             (eval* "clojure.lang.Var/rev"))))))

#?(:clj
   (deftest constructor-test
     (is (= "dude" (eval* "(String. (str \"dude\"))")))
     (is (= "dude" (eval* "(new String (str \"dude\"))")))))

#?(:clj
   (deftest false-arg-overload-test
     (testing "false picks the boolean overload, not a reference one"
       (is (= ["false" "true"] (eval* "[(String/valueOf false) (String/valueOf true)]")))
       (when-not tu/native?
         (is (= [false false false]
                (tu/eval* "[(Boolean. false) (Boolean/valueOf false) (Boolean/logicalAnd true false)]"
                          {:classes {'Boolean Boolean}})))))))

#?(:clj
   (deftest import-test
     (is (true? (eval* "(class? (import clojure.lang.ExceptionInfo))")))
     (is (some? (eval* "(import clojure.lang.ExceptionInfo) ExceptionInfo")))
     (is (thrown-with-msg? Exception #"resolve"
                           (eval* "(import foo.bar.Baz)")))
     (when-not tu/native?
       (is (thrown-with-data? {:line 1}
                              (eval* "(import foo.bar.Baz)"))))))

#?(:cljs
   (deftest instance-methods
     (is (= 102 (tu/eval* "(.charCodeAt \"foo\" 0)" {:classes {'String js/String}})))))

#?(:cljs
   (deftest instance-fields
     (is (= 1 (tu/eval* "(.-x (js-obj \"x\" 1))" {:classes {:allow :all}})))
     (is (= {"a" 2} (tu/eval* "(def obj #js {:a 1}) (set! (.-a obj) 2) (js->clj obj)"
                              {:classes {:allow :all}})))
     (is (= {:foo {:bar :baz}}
            (tu/eval* "(def x #js {:foo #js {}}) (set! (.. x -foo -bar) :baz) (js->clj x :keywordize-keys true)" {:classes {:allow :all}})))))

#?(:cljs
   (deftest ctx-unrestricted-test
     (testing "ctx :unrestricted true enables the interop fast path"
       (is (thrown-with-msg? js/Error #"not allowed"
                             (sci/eval-string "(.toUpperCase \"a\")")))
       (is (= "A" (sci/eval-string "(.toUpperCase \"a\")" {:unrestricted true}))))
     (testing "nested eval-string does not inherit the host eval's unrestrictedness"
       (is (thrown-with-msg? js/Error #"not allowed"
                             (sci/eval-string
                              "(nested-eval \"(.toUpperCase \\\"a\\\")\")"
                              {:unrestricted true
                               :namespaces {'user {'nested-eval (fn [s] (sci/eval-string s))}}}))))
     (testing "merge-opts inherits the ctx value and can override it"
       (let [ctx (sci/init {:unrestricted true})]
         (is (= "A" (sci/eval-string* ctx "(.toUpperCase \"a\")")))
         (is (= "A" (sci/eval-string* (sci/merge-opts ctx {}) "(.toUpperCase \"a\")")))
         (is (thrown-with-msg? js/Error #"not allowed"
                               (sci/eval-string* (sci/merge-opts ctx {:unrestricted false})
                                                 "(.toUpperCase \"a\")")))))))

#?(:clj
   (deftest instance-method-overrides-test
     (testing "override with reflective fallback for unlisted methods"
       (let [opts {:classes {'java.lang.String
                             {:class String
                              :instance-methods {'toString (fn [_s] :dude)
                                                 'lastIndexOf (fn [s needle] (.lastIndexOf ^String s ^String needle))}}}}]
         (is (= :dude (sci/eval-string "(.toString \"foo\")" opts)))
         (is (= 5 (sci/eval-string "(let [needle \"name\"] (.lastIndexOf \"your name\" needle))" opts)))
         (is (= 3 (sci/eval-string "(.length \"foo\")" opts)))))
     (testing "closed class denies unlisted instance methods, true allows via reflection"
       (let [opts {:classes {'java.lang.String
                             {:class String
                              :closed true
                              :instance-methods {'toString (fn [s] (.toString ^String s))
                                                 'toUpperCase true}}}}]
         (is (= "foo" (sci/eval-string "(.toString \"foo\")" opts)))
         (is (= "FOO" (sci/eval-string "(.toUpperCase \"foo\")" opts)))
         (is (thrown-with-msg? Exception #"Method length on class java.lang.String not allowed"
                               (sci/eval-string "(.length \"foo\")" opts)))))
     (testing "class :closed true with no method sections closes everything"
       (let [opts {:classes {'java.lang.String {:class String :closed true}}}]
         (is (thrown-with-msg? Exception #"Method length on class java.lang.String not allowed"
                               (sci/eval-string "(.length \"foo\")" opts)))
         (is (thrown-with-msg? Exception #"Field value on class java.lang.String not allowed"
                               (sci/eval-string "(.-value \"foo\")" opts)))))
     (testing "closed denies unlisted even under :allow :all"
       (let [opts {:classes {:allow :all
                             'java.lang.String {:class String
                                                :instance-methods {:closed true
                                                                   'toString (fn [_] :dude)}}}}]
         (is (= :dude (sci/eval-string "(.toString \"foo\")" opts)))
         (is (thrown-with-msg? Exception #"Method length on class java.lang.String not allowed"
                               (sci/eval-string "(.length \"foo\")" opts)))))
     (testing "overrides on the :public-class target"
       (when-not tu/native?
         (is (= #{:b} (tu/eval* "(.keySet {:a 1})"
                                {:classes {'java.util.Map {:class java.util.Map
                                                           :instance-methods {'keySet (fn [_m] #{:b})}}
                                           :public-class (fn [o]
                                                           (when (instance? java.util.Map o) java.util.Map))}})))))
     (testing "closed class denies unlisted static methods, true allows via reflection"
       (let [opts {:classes {'java.lang.Integer
                             {:class Integer
                              :closed true
                              :static-methods {'parseInt true
                                               'valueOf (fn [_Class _s] :forty-two)}}}}]
         (is (= 42 (sci/eval-string "(Integer/parseInt \"42\")" opts)))
         (is (= :forty-two (sci/eval-string "(Integer/valueOf \"42\")" opts)))
         (is (thrown-with-msg? Exception #"Method toHexString on java.lang.Integer not allowed"
                               (sci/eval-string "(Integer/toHexString 255)" opts)))
         (testing "a static method as a value obeys the same config"
           (is (= [42] (sci/eval-string "(mapv Integer/parseInt [\"42\"])" opts)))
           (is (= :forty-two (sci/eval-string "(let [f Integer/valueOf] (f \"42\"))" opts)))
           (is (thrown-with-msg? Exception #"Method toHexString on java.lang.Integer not allowed"
                                 (sci/eval-string "(let [f Integer/toHexString] (f 255))" opts))))))
     (testing "static override present, unlisted static still reflects without :closed"
       (let [opts {:classes {'java.lang.Integer
                             {:class Integer
                              :static-methods {'valueOf (fn [_Class _s] :forty-two)}}}}]
         (is (= :forty-two (sci/eval-string "(Integer/valueOf \"42\")" opts)))
         (is (= "ff" (sci/eval-string "(Integer/toHexString 255)" opts)))
         (is (= :forty-two (sci/eval-string "(let [f Integer/valueOf] (f \"42\"))" opts)))
         (is (= "ff" (sci/eval-string "(let [f Integer/toHexString] (f 255))" opts)))))
     (testing "section-level :closed closes just that section"
       (let [opts {:classes {'java.lang.Integer
                             {:class Integer
                              :static-methods {:closed true 'parseInt true}
                              :instance-methods {'toString (fn [_i] :dude)}}}}]
         (is (= 42 (sci/eval-string "(Integer/parseInt \"42\")" opts)))
         (is (thrown-with-msg? Exception #"Method toHexString on java.lang.Integer not allowed"
                               (sci/eval-string "(Integer/toHexString 255)" opts)))
         (is (= :dude (sci/eval-string "(.toString (Integer/parseInt \"42\"))" opts)))
         (is (= 42 (sci/eval-string "(.intValue (Integer/parseInt \"42\"))" opts))))
       (let [opts {:classes {'java.lang.Integer
                             {:class Integer
                              :instance-methods {:closed true 'toString (fn [_i] :dude)}}}}]
         (is (= "ff" (sci/eval-string "(Integer/toHexString 255)" opts)))
         (is (= :dude (sci/eval-string "(.toString (Integer/valueOf 42))" opts)))
         (is (thrown-with-msg? Exception #"Method intValue on class java.lang.Integer not allowed"
                               (sci/eval-string "(.intValue (Integer/valueOf 42))" opts)))))
     (testing "overrides win over :allow :all"
       (let [opts {:classes {:allow :all
                             'java.lang.String {:class String
                                                :instance-methods {'toString (fn [_] :dude)}}}}]
         (is (= :dude (sci/eval-string "(.toString \"foo\")" opts)))
         (is (= 3 (sci/eval-string "(.length \"foo\")" opts)))
         (is (= "ff" (sci/eval-string "(Integer/toHexString 255)" opts)))))))

#?(:cljs
   (deftest instance-method-overrides-test
     (testing "override with reflective fallback for unlisted methods"
       (let [opts {:classes {'String {:class js/String
                                      :instance-methods {'toUpperCase (fn [_s] :dude)}}}}]
         (is (= :dude (sci/eval-string "(.toUpperCase \"foo\")" opts)))
         (is (= 102 (sci/eval-string "(.charCodeAt \"foo\" 0)" opts)))))
     (testing "section-level :closed with true reflective allow"
       (let [opts {:classes {'String {:class js/String
                                      :instance-methods {:closed true
                                                         'toUpperCase (fn [_s] :dude)
                                                         'charCodeAt true}}}}]
         (is (= :dude (sci/eval-string "(.toUpperCase \"foo\")" opts)))
         (is (= 102 (sci/eval-string "(.charCodeAt \"foo\" 0)" opts)))
         (is (thrown-with-msg? js/Error #"not allowed"
                               (sci/eval-string "(.toLowerCase \"FOO\")" opts)))))
     (testing "overrides win over :allow :all"
       (let [opts {:classes {:allow :all
                             'String {:class js/String
                                      :instance-methods {'toUpperCase (fn [_] :dude)}}}}]
         (is (= :dude (sci/eval-string "(.toUpperCase \"foo\")" opts)))
         (is (= 102 (sci/eval-string "(.charCodeAt \"foo\" 0)" opts)))))))

#?(:clj
   (deftest static-methods
     (is (= 123 (eval* "(Integer/parseInt \"123\")")))
     (is (= 123 (eval* "(. Integer (parseInt \"123\"))")))
     (is (= 123 (eval* "(. Integer parseInt \"123\")")))
     (is (= 123 (eval* "(Integer/parseInt (str \"12\" \"3\") (inc 9))")))
     (is (= 123 (eval* "(defmacro parse-int [x] `(. Integer (parseInt ~x)))
                        (parse-int \"123\")")))
     (testing "calling static methods on unconfigured classes is not allowed"
       (is (thrown-with-msg? Exception #"Unable to resolve"
                             (eval* "(clojure.lang.Var/find 'clojure.core/int)"))))
     (is (= :dude (sci/eval-string
                   "(Class/forName \"java.lang.String\")"
                   {:imports {'Class 'java.lang.Class}
                    :classes {'java.lang.Class {:class Class
                                                :static-methods {'forName (fn [_Class _forName] :dude)}}}})))
     (is (= :dude (sci/eval-string
                   "(sci.lang.Var/cloneThreadBindings)"
                   {:classes {'sci.lang.Var {:class sci.lang.Var
                                             :static-methods {'cloneThreadBindings (fn [_Class] :dude)}}}})))))

#?(:clj
   (deftest clojure-1_12-interop-test
     (is (= [1 2 3] (eval* "(map Integer/parseInt [\"1\" \"2\" \"3\"])")))
     (is (= [1 2 3] (eval* "(map String/.length [\"1\" \"22\" \"333\"])")))
     (is (= ["1" "22" "333"] (eval* "(map String/new [\"1\" \"22\" \"333\"])")))
     (is (= 3 (eval* "(String/.length \"123\")")))
     (is (= "123" (eval* "(String/new \"123\")")))
     (testing "instance method control applies to qualified Class/.method syntax"
       (let [ov {:classes {'java.lang.String {:class String :instance-methods {'length (fn [_] 999)}}}}
             cl {:classes {'java.lang.String {:class String :closed true}}}]
         (testing "call position"
           (is (= 999 (sci/eval-string "(String/.length \"abc\")" ov)))
           (is (thrown-with-msg? Exception #"Method length on class java.lang.String not allowed"
                                 (sci/eval-string "(String/.length \"abc\")" cl))))
         (testing "value position"
           (is (= [999] (sci/eval-string "(map String/.length [\"abc\"])" ov)))
           (is (thrown-with-msg? Exception #"Method length on class java.lang.String not allowed"
                                 (sci/eval-string "(map String/.length [\"abc\"])" cl))))))))

#?(:clj
   (when-not tu/native?
     (deftest clojure-1_12-array-test
       (let [byte-1 (class (make-array Byte/TYPE 0))
             byte-3 (class (make-array Byte/TYPE 0 0 0))
             String-1 (class (make-array String 0))]
         (is (= (class (make-array Long/TYPE 0)) (eval* "long/1")))
         (is (= (class (make-array Long/TYPE 0 0)) (eval* "long/2") ))
         (is (= (class (make-array Integer/TYPE 0)) (eval* "int/1")))
         (is (= (class (make-array Double/TYPE 0)) (eval* "double/1") ))
         (is (= (class (make-array Short/TYPE 0)) (eval* "short/1") ))
         (is (= (class (make-array Boolean/TYPE 0)) (eval* "boolean/1")))
         (is (= byte-1 (eval* "byte/1")))
         (is (= (class (make-array Float/TYPE 0)) (eval* "float/1")))
         (is (= (class (make-array String 0)) (eval* "String/1")))
         (is (= String-1 (eval* "java.lang.String/1")))
         (is (= (symbol (pr-str byte-1)) (eval* "`byte/1")))
         (is (= (symbol (pr-str byte-3)) (eval* "`byte/3")))
         (is (= (symbol "java.util.UUID/1") (eval* "`java.util.UUID/1")))
         (is (= (symbol (pr-str String-1)) (eval* "`String/1")))
         (is (= (symbol (pr-str String-1)) (eval* "`java.lang.String/1")))
         (is (= [(symbol "long/2")] (eval* "['long/2]") (eval* "`[~'long/2]")))))))

(when-not tu/native?
  (deftest exception-data
    (testing "top-level interop forms have line and column data"
      (let [form-ex-data
            (fn [form]
              (try
                (tu/eval* (str form) {:classes {:allow :all
                                                #?@(:clj ['Long Long])}})
                (is (nil? "shouldn't reach here") (str form))
                (catch #?(:clj Exception :cljs :default) e
                  (ex-data e))))]
        (testing "instance members"
          (are [form]
            (let [actual (form-ex-data form)]
              (and (tu/submap? {:type   :sci/error
                                :line   1
                                :column 1}
                actual)
                (str/includes? (:message actual) "missingMem")))
            '(. 3 missingMem) '(. 3 missingMem 1 2)
            '(.missingMem 3)  '(.missingMem 3 1 2)
            ; these return nil in cljs
            #?@(:clj ['(.-missingMem 3) '(. 3 -missingMem)])))
        #?(:clj
           (testing "static members"
             (are [form]
               (let [actual (form-ex-data form)]
                 (and (tu/submap? {:type   :sci/error
                                   :line   1
                                   :column 1}
                        actual)
                   (str/includes? (:message actual) "missingMem")))
               '(. Long missingMem)  '(. Long missingMem 1 2)
               '(.missingMem Long)   '(.missingMem Long 1 2)
               '(Long/missingMem)    '(Long/missingMem 1 2)
               '(. Long -missingMem) '(.-missingMem Long)
               #_#_'Long/missingMem      '(Long/-missingMem))))))))

(deftest syntax-test
  (when-not tu/native?
    (doseq [expr ["(.)" "(. {})" "(.foo)"]]
      (is (thrown-with-msg? #?(:clj IllegalArgumentException :cljs js/Error)
                            #"Malformed"
                            (try (eval* expr)
                                 (catch #?(:clj Exception :cljs :default) e
                                   (throw #?(:clj (.getCause e))
                                          #?(:cljs (.-cause e))))))))))

;;;; CLJS

#?(:cljs
   (deftest methods-test
     (is (= \C (tu/eval* "(String/fromCharCode 67)" {:classes {'String js/String}})))
     (is (= 42 (tu/eval* "(js/parseInt \"42\")"     {:classes {'js js/global}})))
     (is (= "42"
            (tu/eval* "(.log js/console \"42\")"
                      {:classes {:allow :all
                                 'js #js {:console #js {:log identity}}}})))
     (is (= "42"
            (tu/eval* "(js/console.log \"42\")"
                      {:classes {:allow :all
                                 'js #js {:console #js {:log identity}}}})))
     (is (str/starts-with? (tu/eval* "(.toString js/Math.PI)"
                                     {:classes {:allow :all
                                                'js goog.global}})
                           "3.14"))
     (let [func-without-apply (let [f (fn [_ _ _] 0)]
                                (js/Object.setPrototypeOf f nil)
                                f)]
       (is (= 0 (tu/eval* "(.f foo)"
                          {:classes {:allow :all
                                     'foo #js {:f func-without-apply}}})))
       (is (= 0 (tu/eval* "(foo/f)"
                          {:classes {:allow :all
                                     'foo #js {:f func-without-apply}}}))))))

#?(:cljs
   (deftest field-access-test
     (is (= "NL" (tu/eval* "goog/LOCALE" {:classes {:allow :all
                                                    'goog #js {:LOCALE "NL"}}})))
     (is (= "NL" (tu/eval* "(. js/goog -LOCALE)" {:classes {:allow :all
                                                            'js #js {:goog #js {:LOCALE "NL"}}}})))
     (is (true? (tu/eval* "(some? js/goog.LOCALE)" {:classes {:allow :all
                                                              'js #js {:goog #js {:LOCALE "NL"}}}})))
     (is (true? (tu/eval* "(some? js/Number.POSITIVE_INFINITY)" {:classes {:allow :all
                                                                           'js goog.global}})))))

#?(:cljs
   (deftest constructor-test
     (is (= 42 (tu/eval* "(js/parseInt (.-message (js/Error. \"42\")))"
                         {:classes {:allow :all
                                    'js js/global}})))
     (is (= 42 (tu/eval* "(let [err js/Error] (js/parseInt (.-message (err. \"42\"))))"
                         {:classes {:allow :all
                                    'js js/global}})))
     (is (= 42 (tu/eval* "(def err js/Error) (js/parseInt (.-message (err. \"42\")))"
                         {:classes {:allow :all
                                    'js js/global}})))
     (is (=  [{"msg" "hello"}]
             (tu/eval* "(def pkg #js {:SomeConstructor js/Array}) (js->clj (new (.. pkg -SomeConstructor) #js {:msg \"hello\"}))"
                       {:classes {'js goog.global :allow :all}})))
     (is (= "foo" (sci/eval-string "(str (foo/String. \"foo\"))" {:namespaces {'foo {'String js/String}}})))))

#?(:cljs
   (when-not (tu/planck-env?)
     #?(:cljs
        (def fs (let [m (js->clj (js/require "fs"))]
                  (zipmap (map symbol (keys m)) (vals m)))))
     #?(:cljs
        (deftest object-as-namespace-test
          (is (str/includes?
               (tu/eval* "(str (fs/readFileSync \"README.md\"))" {:namespaces {'fs fs}})
               "EPL"))))))

#?(:cljs
   (deftest js-reader-test
     (is (= (js->clj #js [1 2 3]) (js->clj (tu/eval* "#js [1 2 3]" {}))))))

#?(:cljs
   (deftest preserve-clojure-vals-in-args-test
     (testing "interop doesn't convert values to Clojure values automatically"
       (async done
              (.then (tu/eval* "(.then (.resolve js/Promise {:a 1}) (clojure.core/fn [{:keys [:a] :as m}] a))"
                               {:classes
                                {'js goog/global :allow :all}})
                     (fn [a]
                       (is (= 1 a))
                       (done)))))))

#?(:cljs
   (deftest dot-in-js-invocation-test
     (when-not (tu/planck-env?)
       (is (str/includes?
            (tu/eval* "(first (js/process.argv.slice 0))"
                      {:classes
                       {'js goog/global :allow :all}})
            "node")))
     (is (tu/eval* "(js/Promise.all [])"
                   {:classes
                    {'js goog/global :allow :all}}))))


#?(:cljs (def persistent-queue (let [x PersistentQueue]
                                 (gobj/set x "EMPTY" PersistentQueue.EMPTY)
                                 x)))

#?(:cljs
   (deftest dotted-reference-test
     (is (= 1 (sci/eval-string "(def x #js {:a 1 :b #js {:c 2}}) x.a" {:classes {'js goog/global}})))
     (is (= 2 (sci/eval-string "(def x #js {:a 1 :b #js {:c 2}}) x.b.c" {:classes {'js goog/global}})))
     (is (= 1 (sci/eval-string "(ns foo.bar) (def x #js {:a #js {:b 1}}) (ns bar) foo.bar.x.a.b")))
     (is (= 1 (sci/eval-string "(ns foo.bar) (def x #js {:a #js {:b 1}}) (ns bar) foo.bar/x.a.b")))
     (testing "var ref"
       (is (= PersistentQueue.EMPTY (sci/eval-string "(def x PersistentQueue.EMPTY) x" {:namespaces {'clojure.core {'PersistentQueue (sci/new-var 'x persistent-queue)}}})))
       (is (= 2 (sci/eval-string "(def x #js {:inc inc}) (x.inc 1)"))))
     (testing "non-var ref"
       (is (= PersistentQueue.EMPTY
              (sci/eval-string "(def x PersistentQueue.EMPTY) x"
                               {:namespaces {'clojure.core {'PersistentQueue persistent-queue}}}))))
     (testing "with cljs.core prefix"
       (is (= PersistentQueue.EMPTY
              (sci/eval-string "(def x cljs.core/PersistentQueue.EMPTY) x"
                               {:namespaces {'clojure.core {'PersistentQueue persistent-queue}}})
              (sci/eval-string "(def x cljs.core.PersistentQueue.EMPTY) x"
                               {:namespaces {'clojure.core {'PersistentQueue persistent-queue}}}))))
     (testing "local ref"
       (is (= 1 (sci/eval-string "(let [x #js {:a 1}] x.a)")))
       (is (= 3 (sci/eval-string "(let [a #js {:b #js {:c 3}}] a.b.c)"))))))

#?(:cljs
   (deftest delayed-lookup-test
     (is (true? (tu/eval* "(def f (fn [] (when js/document (js/document.getElementById \"foo\")) true)) (f)"
                          {:classes
                           {'js goog/global :allow :all}})))

     (is (true? (tu/eval* "(when js/document js/document.getElementById) true"
                          {:classes
                           {'js goog/global :allow :all}})))))

#?(:cljs (deftest local-interop-test
           (is (= 1 (tu/eval* "(let [j #js {:a (fn [] 1)}] (j.a))" nil)))))

#?(:clj (def type-hint-config {:classes {'java.util.concurrent.Executors java.util.concurrent.Executors
                                         'java.util.concurrent.ThreadPoolExecutor java.util.concurrent.ThreadPoolExecutor
                                         'java.util.concurrent.Callable java.util.concurrent.Callable
                                         'java.util.concurrent.FutureTask java.util.concurrent.FutureTask
                                         'java.lang.Runnable java.lang.Runnable
                                         'java.util.concurrent.ExecutorService java.util.concurrent.ExecutorService}
                               :imports {'Runnable 'java.lang.Runnable
                                         'Callable 'java.util.concurrent.Callable}}))

#?(:clj
   (deftest type-hint-test
     (testing "string type hints"
       (is (string? (sci/eval-string "(defn read-string [^\"[B\" v] (String. v)) (read-string \"1\")"))))
     (testing "runnable"
       (testing "type hinting local with runnable returns nil on futuretask get"
         (is (nil? (sci/eval-string "(def fut (let [^java.lang.Runnable f (fn [] 3)] (.submit (java.util.concurrent.Executors/newCachedThreadPool) f))) (.get fut)" type-hint-config))))
       (testing "type hinting local on value with runnable returns nil on futuretask get"
         (is (nil? (sci/eval-string "(def fut (let [f ^java.lang.Runnable (fn [] 3)] (.submit (java.util.concurrent.Executors/newCachedThreadPool) f))) (.get fut)" type-hint-config))))
       (testing "type hinting local on value with runnable returns nil on futuretask get"
         (is (nil? (sci/eval-string "(def fut (let [f ^java.lang.Runnable (identity (fn [] 3))] (.submit (java.util.concurrent.Executors/newCachedThreadPool) f))) (.get fut)" type-hint-config))))
       (testing "type hinting on expression with runnable returns nil on futuretask get"
         (is (nil? (sci/eval-string "(def fut (let [f (fn [] 3)] (.submit (java.util.concurrent.Executors/newCachedThreadPool) ^java.lang.Runnable f))) (.get fut)" type-hint-config))))
       (testing "type hinting on fn expression as argument with runnable returns nil on futuretask get"
         (is (nil? (sci/eval-string "(def fut (.submit (java.util.concurrent.Executors/newCachedThreadPool) ^java.lang.Runnable (fn [] 3))) (.get fut)" type-hint-config))))
       (testing "type hinting on fn call expression as argument with runnable returns nil on futuretask get"
         (is (nil? (sci/eval-string "(def fut (.submit (java.util.concurrent.Executors/newCachedThreadPool) ^java.lang.Runnable (identity (fn [] 3)))) (.get fut)" type-hint-config))))
       (testing "type hinting fn argument with runnable returns nil on futuretask get"
         (is (nil? (sci/eval-string "(defn fut [^Runnable f] (.submit (java.util.concurrent.Executors/newCachedThreadPool) ^java.lang.Runnable f)) (.get (fut (fn [] 3)))" type-hint-config)))))
     (testing "callable"
       (testing "type hinting with callable returns nil on futuretask get"
         (is (= 3 (sci/eval-string "(def fut (let [^java.util.concurrent.Callable f (fn [] 3)] (.submit (java.util.concurrent.Executors/newCachedThreadPool) f))) (.get fut)" type-hint-config))))
       (testing "type hinting fn argument with callable returns nil on futuretask get"
         (is (= 3 (sci/eval-string "(defn fut [^java.util.concurrent.Callable f] (.submit (java.util.concurrent.Executors/newCachedThreadPool) f)) (.get (fut (fn [] 3)))" type-hint-config))))
       (testing "type hinting on fn expression as argument with Callable returns nil on futuretask get"
         (is (= 3 (sci/eval-string "(def fut (.submit (java.util.concurrent.Executors/newCachedThreadPool) ^java.util.concurrent.Callable (fn [] 3))) (.get fut)" type-hint-config))))
       (testing "similar cases but with qualified interop"
         (is (= [nil nil nil 3 3 3] (sci/eval-string "(def ^java.util.concurrent.ExecutorService thread-pool (java.util.concurrent.Executors/newCachedThreadPool))
[
@(java.util.concurrent.ExecutorService/.submit thread-pool ^Runnable (fn [] 3))
@(^[Runnable] java.util.concurrent.ExecutorService/.submit thread-pool (fn [] 3))
@((identity ^[Runnable] java.util.concurrent.ExecutorService/.submit) thread-pool (fn [] 3))
@(java.util.concurrent.ExecutorService/.submit thread-pool ^Callable (fn [] 3))
@(^[Callable] java.util.concurrent.ExecutorService/.submit thread-pool (fn [] 3))
@((identity ^[Callable] java.util.concurrent.ExecutorService/.submit) thread-pool (fn [] 3))
]"
                                    type-hint-config)))))
     (testing "functional interface adaptation on instance target"
       (is (true? (sci/eval-string
                   "(let [^java.util.function.Predicate p even?] (.test p 42))"
                   {:classes {'java.util.function.Predicate java.util.function.Predicate}}))))
     (testing "functional interface adaptation with inferred tag"
       (is (true? (sci/eval-string
                   "(let [^java.util.function.Predicate p even?, q p] (.test q 42))"
                   {:classes {'java.util.function.Predicate java.util.function.Predicate}}))))
     (testing "a set as Predicate throws ClassCastException"
       (is (= :cce (sci/eval-string
                    "(let [l (java.util.ArrayList. [1 2 3])]
                       (try (.removeIf l #{1 2}) (catch ClassCastException _ :cce)))"
                    {:classes {'java.util.ArrayList java.util.ArrayList
                               'ClassCastException ClassCastException}}))))
     (testing "a fn returning a boolean as Predicate removes the matches"
       (is (= [3] (sci/eval-string
                   "(let [l (java.util.ArrayList. [1 2 3])]
                      (.removeIf l #(boolean (#{1 2} %))) (vec l))"
                   {:classes {'java.util.ArrayList java.util.ArrayList}}))))
     (testing "tag inference: Runnable vs Callable"
       (is (nil? (sci/eval-string
                  "(let [^java.lang.Runnable f (fn [] 42), g f] (.run g))"
                  {:classes {'java.lang.Runnable java.lang.Runnable}})))
       (is (= 42 (sci/eval-string
                   "(let [^java.util.concurrent.Callable f (fn [] 42), g f] (.call g))"
                   {:classes {'java.util.concurrent.Callable java.util.concurrent.Callable}}))))
     (testing "type hint on interop argument"
       ;; this test assumes clojure/core.clj comes from a jar file
       ;; the test will fail when not processing the type hint on the interop argument
       (sci/eval-string "(.getJarEntry ^java.net.JarURLConnection (.openConnection resource))"
                        {:bindings {'resource (io/resource "clojure/core.clj")}
                         :classes {'java.net.URL java.net.URL
                                   'java.net.JarURLConnection java.net.JarURLConnection}}))
     (testing "wrong type hint falls back to actual runtime class"
       (is (= 21 (sci/eval-string
                   "(let [^String x (StringBuilder. \"hello\")] (.capacity x))"
                   {:classes {'String String 'StringBuilder StringBuilder :allow :all}}))))
))

#?(:cljs
   (deftest issue-987-munged-method-or-property-name-test
     (is (= 1 (sci/eval-string "(def x #js {:foo_bar 1}) (.-foo-bar x)" {:classes {:allow :all}})))
     (is (= 1 (sci/eval-string "(def x #js {:foo_bar (fn [] 1)}) (.foo-bar x)" {:classes {:allow :all}})))
     (testing "reserved keyword munging is bypassed"
       (is (= 1 (sci/eval-string "(def x #js {:catch (fn [] 1)}) (.catch x)" {:classes {:allow :all}})))
       (is (= 1 (sci/eval-string "d/foo-bar" {:imports {'d 'dude}
                                              :classes {:allow :all 'dude #js {:foo_bar 1}}})))
       (is (= 1 (sci/eval-string "(d/foo-bar)" {:imports {'d 'dude}
                                                :classes {:allow :all 'dude #js {:foo_bar (fn [] 1)}}}))))
     (is (= {:foo_bar 1} (sci/eval-string "(js->clj (doto #js {} (set! -foo-bar 1)) :keywordize-keys true)" {:classes {:allow :all}})))
     (testing "set! writes the munged key the read path reads"
       (is (= {:foo_bar 1} (sci/eval-string "(js->clj (let [o #js {}] (set! (.-foo-bar o) 1) o) :keywordize-keys true)" {:classes {:allow :all}})))
       (is (= 1 (sci/eval-string "(let [o #js {}] (set! (.-foo-bar o) 1) (.-foo-bar o))" {:classes {:allow :all}})))
       (is (= {:catch 1} (sci/eval-string "(js->clj (doto #js {} (set! -catch 1)) :keywordize-keys true)" {:classes {:allow :all}})))
       (is (= 1 (sci/eval-string "(let [o #js {}] (set! (.-catch o) 1) (.-catch o))" {:classes {:allow :all}}))))
     (testing "dotted access"
       (is (= 2 (sci/eval-string "(def x #js {:a 1 :foo_bar #js {:catch 2}}) x.foo-bar.catch" {:classes {'js goog/global}})))
       (is (= 3 (sci/eval-string "(let [a #js {:foo_bar #js {:catch 3}}] a.foo-bar.catch)"))))))

#?(:clj
   (deftest issue-987-deftype-munged-fields-test
     ;; these cases don't work in CLJS yet because {:classes {:allow :all}} takes the fast path
     ;; perhaps we can fix this by exposing the deftype as an Object in CLJS with mutated fields
     (is (= 1 (sci/eval-string "(deftype Foo [foo-bar]) (.-foo-bar (->Foo 1))" {:classes {:allow :all}})))
     ;; this doesn't work yet either, but not common in Clojure
     #_(is (= 1 (sci/eval-string "(deftype Foo [foo-bar]) (.-foo_bar (->Foo 1))" {:classes {:allow :all}})))))

#?(:cljs
   (deftest this-as-test
     (testing "this-as captures method receiver"
       (is (= "hello"
              (tu/eval* "(defn foo [] (this-as t (.-text t)))
                         (.foo #js {:text \"hello\" :foo foo})"
                        {:classes {:allow :all}}))))
     (testing "this-as with loop inside"
       (is (= "hello"
              (tu/eval* "(defn foo []
                           (this-as t
                             (loop [] (.-text t))))
                         (.foo #js {:text \"hello\" :foo foo})"
                        {:classes {:allow :all}}))))
     (testing "this-as with loop returns receiver"
       (is (true?
            (tu/eval* "(defn foo [] (this-as t (loop [] t)))
                       (def x #js {:foo foo})
                       (= x (.foo x))"
                      {:classes {:allow :all}}))))))

#?(:clj
   (deftest string-type-hint-sandbox-bypass-test
     ;; Security regression: a string type-hint must not bypass the :classes
     ;; allowlist. sci.impl.interop/resolve-type-hint used to call (Class/forName sym)
     ;; directly for string tags, loading and static-initializing any class on the
     ;; classpath, even when not in :classes. The analyzer resolves arg type-hints at
     ;; analysis time, so analyzing the form was enough to trigger the load - the
     ;; method call need not succeed.
     ;; PoC class StaticInitOracle (test-resources) is NOT in the default allowlist;
     ;; its static initializer sets a system property we can observe from the host.
     (testing "string type-hint to off-allowlist class does not load/init the class"
       (System/clearProperty "sci.static.init.oracle")
       (try
         (sci/eval-string "(let [a 1] (.length \"abc\" ^\"StaticInitOracle\" a))")
         (catch Exception _ nil))
       (is (nil? (System/getProperty "sci.static.init.oracle"))
           "off-allowlist class must not be loaded via a string type-hint"))
     (testing "string type-hint with non-existent class is not a ClassNotFoundException oracle"
       ;; pre-fix this leaked (Class/forName "zzz.NoSuchClass") => ClassNotFoundException
       ;; back to the caller; post-fix the hint resolves to nil and is ignored.
       (let [ex (try
                  (sci/eval-string "(let [a 1] (.length \"abc\" ^\"zzz.NoSuchClass\" a))")
                  nil
                  (catch Exception e e))]
         (is (not (instance? ClassNotFoundException
                             (clojure.stacktrace/root-cause (or ex (Exception.))))))))
     (testing "string type-hint to an allowlisted class still resolves"
       ;; java.lang.String is in the default allowlist; the hint must keep working.
       (is (= 1 (sci/eval-string "(let [x \"b\"] (.indexOf \"abcabc\" ^\"java.lang.String\" x))"))))
     (testing "array-descriptor string hint resolves through the element class"
       ;; primitive element arrays are always allowed
       (is (= "hi" (sci/eval-string "(String. ^\"[B\" (byte-array [104 105]))"))))
     (testing "array-descriptor with an off-allowlist element class does not load it"
       (System/clearProperty "sci.static.init.oracle")
       (try
         (sci/eval-string "(let [a 1] (.indexOf \"abcabc\" ^\"[LStaticInitOracle;\" a))")
         (catch Exception _ nil))
       (is (nil? (System/getProperty "sci.static.init.oracle"))
           "off-allowlist element class must not be loaded via an array-descriptor hint"))
     (testing "array element gated through :classes for a custom-registered class"
       ;; PublicFields is not in the default allowlist; once registered, both the
       ;; string descriptor hint and 1.12 array notation resolve through the element.
       (is (= 1 (sci/eval-string
                 "(alength ^\"[LPublicFields;\" (into-array PublicFields [(PublicFields.)]))"
                 {:classes {'PublicFields PublicFields}})))
       (is (true? (sci/eval-string
                   "(= PublicFields/1 (class (make-array PublicFields 0)))"
                   {:classes {'PublicFields PublicFields}}))))))

#?(:clj
   (deftest instance-callsite-cache-test
     (testing "overloaded site re-resolves when the argument classes change"
       (is (= "a1b2.0ca1b2.0c"
              (sci/eval-string
               "(let [sb (StringBuilder.)] (doseq [x [\"a\" 1 \"b\" 2.0 \"c\" \"a\" 1 \"b\" 2.0 \"c\"]] (.append sb x)) (str sb))"
               {:classes {:allow :all 'StringBuilder StringBuilder}}))))
     (testing "cache rebuilds when the receiver class changes"
       (is (= ["a" "1" "2.0" "a" "1" "2.0"]
              (sci/eval-string "(mapv #(.toString %) [\"a\" 1 2.0 \"a\" 1 2.0])"
                               {:classes {:allow :all}}))))
     (testing "boxed widening keeps working on cache hits"
       (is (= [3 3 3]
              (sci/eval-string
               "(let [al (java.util.concurrent.atomic.AtomicLong.)] (mapv (fn [_] (do (.set al (Integer/valueOf 3)) (.get al))) [0 1 2]))"
               {:classes {:allow :all
                          'Integer Integer
                          'java.util.concurrent.atomic.AtomicLong java.util.concurrent.atomic.AtomicLong}}))))
     (testing "nil forces re-resolution away from a cached primitive overload"
       ;; the first call caches append(int); invoking that entry with nil would
       ;; throw in argument boxing, so this only passes when the class guard
       ;; re-resolves to a non-primitive overload
       (is (= "49null50"
              (sci/eval-string
               "(let [sb (StringBuilder.)] (doseq [x [(int 49) nil (int 50)]] (.append sb x)) (str sb))"
               {:classes {:allow :all 'StringBuilder StringBuilder}}))))
     (testing "hinted argument selects its overload on every call"
       (is (= [true true]
              (sci/eval-string
               "(defn f [^Object x] (let [sb (StringBuilder.)] (.append sb x) (str sb)))
                (mapv (fn [_] (.startsWith (f (char-array \"ab\")) \"[C\")) [0 1])"
               {:classes {:allow :all 'StringBuilder StringBuilder}}))))
     (testing "site with hinted and unhinted arguments re-resolves when the unhinted class changes"
       (is (= "2.01a"
              (sci/eval-string
               "(let [sb (StringBuilder.) f (fn [^long i x] (.insert sb i x))] (doseq [x [\"a\" 1 2.0]] (f 0 x)) (str sb))"
               {:classes {:allow :all 'StringBuilder StringBuilder}}))))
     (testing "a type error on a warm site does not poison the cache"
       (let [ctx (sci/init {:classes {:allow :all 'StringBuilder StringBuilder}})]
         (sci/eval-string* ctx "(def sb (StringBuilder.)) (defn f [x] (.setLength sb x) (str sb))")
         (is (= "" (sci/eval-string* ctx "(f 0)")))
         (is (thrown? Exception (sci/eval-string* ctx "(f \"boom\")")))
         (is (= "" (sci/eval-string* ctx "(f 0)")))))
     (testing "a type error on a warm hinted site does not poison the cache"
       (let [ctx (sci/init {:classes {:allow :all 'StringBuilder StringBuilder}})]
         (sci/eval-string* ctx "(defn f [^String x] (let [sb (StringBuilder.)] (.append sb x) (str sb)))")
         (is (= "a" (sci/eval-string* ctx "(f \"a\")")))
         (is (thrown? Exception (sci/eval-string* ctx "(f 1)")))
         (is (= "b" (sci/eval-string* ctx "(f \"b\")")))))
     (testing "hinted site resolves its overload once"
       (let [ctx (sci/init {:classes {:allow :all 'StringBuilder StringBuilder}})
             resolve-method reflector/resolve-method
             calls (atom 0)]
         (sci/eval-string* ctx "(def sb (StringBuilder.)) (defn f [^String x] (.append sb x))")
         (with-redefs [reflector/resolve-method
                       (fn [& args] (swap! calls inc) (apply resolve-method args))]
           (sci/eval-string* ctx "(dotimes [_ 3] (f \"a\"))"))
         (is (= 1 @calls))))))

#?(:clj
   (deftest static-callsite-cache-test
     (testing "overloaded static site re-resolves when the argument classes change"
       (is (= [3 3 3.5 3 3 3.5]
              (sci/eval-string "(mapv (fn [x] (Math/abs x)) [(int -3) (long -3) -3.5 (int -3) (long -3) -3.5])"
                               {:classes {:allow :all 'Math Math}}))))
     (testing "single-candidate static site stays correct over repeated calls"
       (is (= 5.0 (sci/eval-string "(loop [i 0 acc 0.0] (if (< i 5) (recur (inc i) (+ acc (Math/floor 1.5))) acc))"
                                   {:classes {:allow :all 'Math Math}}))))
     (testing "static method as value re-resolves when the arity changes"
       (is (= [42 5 42 5]
              (sci/eval-string "(let [f Long/parseLong] [(f \"42\") (f \"101\" 2) (f \"42\") (f \"101\" 2)])"
                               {:classes {:allow :all 'Long Long}}))))
     (testing "static method as value re-resolves when the argument classes change"
       (is (= ["42" "4.2" "a" "42"]
              (sci/eval-string "(mapv String/valueOf [42 4.2 \\a 42])"
                               {:classes {:allow :all 'String String}}))))
     (testing "a type error on a warm static site does not poison the cache"
       (let [ctx (sci/init {:classes {:allow :all 'Integer Integer}})]
         (sci/eval-string* ctx "(defn f [x] (Integer/parseInt x))")
         (is (= 42 (sci/eval-string* ctx "(f \"42\")")))
         (is (thrown? Exception (sci/eval-string* ctx "(f :kw)")))
         (is (= 42 (sci/eval-string* ctx "(f \"42\")")))))))

#?(:clj
   (deftest constructor-callsite-cache-test
     (testing "overloaded constructor site re-resolves when the argument classes change"
       (is (= ["a" "" "b" "" "a"]
              (sci/eval-string "(mapv (fn [x] (str (StringBuilder. x))) [\"a\" (int 16) \"b\" (int 8) \"a\"])"
                               {:classes {:allow :all 'StringBuilder StringBuilder}}))))
     (testing "overload selection per argument class on one site"
       (is (= ["1.5" "2" "3.5" "4" "1.5"]
              (sci/eval-string "(mapv (fn [x] (.toString (java.math.BigDecimal. x))) [\"1.5\" (int 2) 3.5 (long 4) \"1.5\"])"
                               {:classes {:allow :all 'java.math.BigDecimal java.math.BigDecimal}}))))
     (testing "zero-argument constructor site stays correct over repeated calls"
       (is (= [0 0 0]
              (sci/eval-string "(mapv (fn [_] (count (java.util.ArrayList.))) [0 1 2])"
                               {:classes {:allow :all 'java.util.ArrayList java.util.ArrayList}}))))
     (testing "constructor as value re-resolves when the arity changes"
       (is (= ["" "x" "" "x"]
              (sci/eval-string "(let [f StringBuilder/new] (mapv str [(f) (f \"x\") (f) (f \"x\")]))"
                               {:classes {:allow :all 'StringBuilder StringBuilder}}))))
     (testing "constructor as value re-resolves when the argument classes change at one arity"
       (is (= ["x" "" "y" ""]
              (sci/eval-string "(let [f StringBuilder/new] (mapv str [(f \"x\") (f (int 16)) (f \"y\") (f (int 8))]))"
                               {:classes {:allow :all 'StringBuilder StringBuilder}}))))
     (testing "a type error on a warm constructor site does not poison the cache"
       (let [ctx (sci/init {:classes {:allow :all 'java.io.File java.io.File}})]
         (sci/eval-string* ctx "(defn f [x] (.getPath (java.io.File. x)))")
         (is (= "a" (sci/eval-string* ctx "(f \"a\")")))
         (is (thrown? Exception (sci/eval-string* ctx "(f (int 3))")))
         (is (= "a" (sci/eval-string* ctx "(f \"a\")")))))))

#?(:clj
   (deftest field-callsite-cache-test
     (testing "static field reads stay live after host mutation"
       (let [ctx (sci/init {:classes {'PublicFields PublicFields}})
             orig PublicFields/staticFoo]
         (try
           (sci/eval-string* ctx "(defn f [] PublicFields/staticFoo)")
           (is (= "static field" (sci/eval-string* ctx "(f)")))
           (.set (.getField PublicFields "staticFoo") nil "mutated")
           (is (= "mutated" (sci/eval-string* ctx "(f)")))
           (finally (.set (.getField PublicFields "staticFoo") nil orig)))))
     (testing "instance field reads stay live after host mutation"
       (let [ctx (sci/init {:classes {'PublicFields PublicFields}})
             o (PublicFields.)
             f (sci/eval-string* ctx "(fn [o] (.-x o))")]
         (is (= 3 (f o)))
         (set! (. o x) 9)
         (is (= 9 (f o)))))
     (testing "receiver class change re-resolves the field"
       (is (= [3 1 3]
              (sci/eval-string "(mapv (fn [o] (.-x o)) [(PublicFields.) (java.awt.Point. 1 2) (PublicFields.)])"
                               {:classes {'PublicFields PublicFields
                                          'java.awt.Point java.awt.Point}}))))
     (testing "zero-arg method syntax falls back to the field on repeated calls"
       (is (= [3 3 3]
              (sci/eval-string "(let [o (PublicFields.)] (mapv (fn [_] (.x o)) [0 1 2]))"
                               {:classes {'PublicFields PublicFields}}))))
     (testing "a method still wins over a field with the same name"
       (is (= ["instance method" "instance field" "instance method"]
              (sci/eval-string "(let [o (PublicFields.)] [(.instanceFoo o) (.-instanceFoo o) (.instanceFoo o)])"
                               {:classes {'PublicFields PublicFields}}))))
     (testing "a missing field on a warm site does not poison the cache"
       (let [ctx (sci/init {:classes {'PublicFields PublicFields 'String String :allow :all}})
             f (sci/eval-string* ctx "(fn [o] (.-x o))")]
         (is (= 3 (f (PublicFields.))))
         (is (thrown? Exception (f "no fields here")))
         (is (= 3 (f (PublicFields.))))))))
