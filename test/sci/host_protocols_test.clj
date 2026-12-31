(ns sci.host-protocols-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [sci.core :as sci]
   [sci.impl.opts :as opts]))

(defprotocol Shape
  "Shape doc"
  (area [this] "Area doc")
  (scaled [this k] [this k extra]))

(defprotocol Marker)

(defprotocol WithObject (describe [this]))
(extend-protocol WithObject
  Object (describe [_] :object)
  nil (describe [_] :nil))

(defprotocol WithMap (map-kind [this]))
(extend-type clojure.lang.IPersistentMap WithMap (map-kind [_] :map))

(defprotocol ViaMeta :extend-via-metadata true (via [this]))

(defprotocol ViaMetaObject :extend-via-metadata true (first-method [this]) (second-method [this]))
(extend-protocol ViaMetaObject
  Object (first-method [_] :object) (second-method [_] :object))

(defprotocol MethodFirst (method-first [this]))

(defprotocol Prior (prior [this]))
(extend-type sci.impl.records.SciRecord Prior (prior [_] :host))

(defprotocol Late (late [this]))

(defprotocol LateClass (late-class [this]))

(defprotocol ^:private Private (private-method [this]))

(defprotocol Other (other [this]))

(def string-keys (sorted-map "a" 1))

(def ^{:protocol #'Shape} renamed area)

(create-ns 'sci.host-protocols-test.other)
(binding [*ns* (the-ns 'sci.host-protocols-test.other)]
  (eval '(clojure.core/defprotocol Shape (area [this])))
  (eval '(clojure.core/defprotocol Other (other [this x]))))

(defrecord HostShape [n] Shape (area [_] n) (scaled [_ k] (* n k)))
(extend-type Long Shape (area [x] x))

(def host-ns (sci/create-ns 'host))

(def copied
  {'Shape (sci/copy-var Shape host-ns)
   'area (sci/copy-var area host-ns)
   'scaled (sci/copy-var scaled host-ns)
   'Marker (sci/copy-var* #'Marker host-ns)
   'WithObject (sci/copy-var* #'WithObject host-ns)
   'describe (sci/copy-var* #'describe host-ns)
   'WithMap (sci/copy-var* #'WithMap host-ns)
   'map-kind (sci/copy-var* #'map-kind host-ns)
   'ViaMeta (sci/copy-var* #'ViaMeta host-ns)
   'via (sci/copy-var* #'via host-ns)
   'ViaMetaObject (sci/copy-var* #'ViaMetaObject host-ns)
   'first-method (sci/copy-var* #'first-method host-ns)
   'second-method (sci/copy-var* #'second-method host-ns)
   'Prior (sci/copy-var* #'Prior host-ns)
   'prior (sci/copy-var* #'prior host-ns)
   'Other (sci/copy-var* #'Other host-ns)
   'other (sci/copy-var* #'other host-ns)
   'Late (sci/copy-var* #'Late host-ns)
   'late (sci/copy-var* #'late host-ns)
   'Shape2 (sci/copy-var* (resolve 'sci.host-protocols-test.other/Shape) host-ns)
   'area2 (sci/copy-var* (resolve 'sci.host-protocols-test.other/area) host-ns)
   'Other2 (sci/copy-var* (resolve 'sci.host-protocols-test.other/Other) host-ns)
   'other2 (sci/copy-var* (resolve 'sci.host-protocols-test.other/other) host-ns)
   'host-shape (sci/new-var 'host-shape (->HostShape 5) {:ns host-ns})})

(def area* @(get copied 'area))
(def scaled* @(get copied 'scaled))
(def describe* @(get copied 'describe))
(def map-kind* @(get copied 'map-kind))
(def prior* @(get copied 'prior))
(def other* @(get copied 'other))
(def late* @(get copied 'late))

(defn new-ctx [] (sci/init {:namespaces {'host copied}}))

(defn eval* [s] (sci/eval-string* (new-ctx) s))

(deftest implement-in-body-test
  (testing "defrecord"
    (let [sq (eval* "(defrecord Sq [s] host/Shape (area [_] (* s s)) (scaled [_ k] (->Sq (* s k)))) (->Sq 3)")]
      (is (= 9 (area* sq)))
      (is (= 36 (area* (scaled* sq 2))))
      (is (= 16 (area* (assoc sq :s 4))))))
  (testing "deftype"
    (is (= 9 (area* (eval* "(deftype Sq [s] host/Shape (area [_] (* s s))) (->Sq 3)")))))
  (testing "deftype with a mutable field"
    (let [c (eval* "(deftype C [^:unsynchronized-mutable n] host/Shape (area [_] (set! n (inc n)) n)) (->C 0)")]
      (is (= [1 2] [(area* c) (area* c)]))))
  (testing "reify"
    (is (= 42 (area* (eval* "(reify host/Shape (area [_] 42))")))))
  (testing "calls from SCI"
    (is (= [9 42] (eval* "(defrecord Sq [s] host/Shape (area [_] (* s s)))
                          [(host/area (->Sq 3)) (host/area (reify host/Shape (area [_] 42)))]"))))
  (testing "multiple arities"
    (doseq [form ["(defrecord T [] host/Shape (scaled [_ k] [k]) (scaled [_ k e] [k e])) (->T)"
                  "(deftype T [] host/Shape (scaled [_ k] [k]) (scaled [_ k e] [k e])) (->T)"
                  "(reify host/Shape (scaled [_ k] [k]) (scaled [_ k e] [k e]))"
                  "(deftype T [] host/Shape (scaled [_ k] [k]) (scaled [_ k e] [k e]) host/Shape) (->T)"
                  "(deftype T [] host/Shape (scaled [_ k] [k]) host/Shape (scaled [_ k e] [k e])) (->T)"
                  "(deftype T [] host/Other (scaled [_ k] [k]) host/Shape (scaled [_ k e] [k e])) (->T)"]]
      (let [x (eval* form)]
        (is (= [[1] [1 2]] [(scaled* x 1) (scaled* x 1 2)]) form))))
  (testing "recur in a method"
    (is (= 0 (scaled* (eval* "(deftype T [] host/Shape (scaled [_ k] (if (pos? k) (recur (dec k)) k))) (->T)") 3)))
    (is (= 0 (scaled* (eval* "(defrecord T [] host/Shape (scaled [_ k] (if (pos? k) (recur (dec k)) k))) (->T)") 3))))
  (testing "instance? of the type inside a method"
    (is (true? (area* (eval* "(defrecord T [] host/Shape (area [this] (instance? T this))) (->T)")))))
  (testing "a method listed under another protocol"
    (doseq [form ["(deftype T [] host/Shape host/Other (area [_] 1) (other [_] 2)) (->T)"
                  "(defrecord T [] host/Shape host/Other (area [_] 1) (other [_] 2)) (->T)"]]
      (let [x (eval* form)]
        (is (= [1 2] [(area* x) (other* x)]) form))))
  (testing "two protocols with the same method name and different arities"
    (doseq [form ["(deftype T [] host/Other (other [_] 1) (other [_ x] [x]) host/Other2) (->T)"
                  "(defrecord T [] host/Other (other [_] 1) (other [_ x] [x]) host/Other2) (->T)"]]
      (is (= [1 [2]] (eval* (str "(let [t (do " form ")] [(host/other t) (host/other2 t 2)])"))) form)))
  (testing "two protocols with the same method name"
    (doseq [form ["(deftype T [] host/Shape (area [_] 1) host/Shape2 (area [_] 2)) (->T)"
                  "(defrecord T [] host/Shape (area [_] 1) host/Shape2 (area [_] 2)) (->T)"]]
      (is (= [1 2] (eval* (str "(let [t (do " form ")] [(host/area t) (host/area2 t)])"))) form)))
  (testing "Object, a SCI protocol and a host protocol in one type"
    (is (= ["str" 1 2]
           (eval* "(defprotocol P (p [_]))
                   (deftype T [] Object (toString [_] \"str\") P (p [_] 1) host/Shape (area [_] 2))
                   (let [t (->T)] [(str t) (p t) (host/area t)])"))))
  (testing "an undeclared method throws"
    (is (thrown-with-msg? Exception #"Can't define method not in protocol sci.host-protocols-test/Shape: nope"
                          (eval* "(deftype T [] host/Shape (nope [_] 1))")))
    (is (thrown-with-msg? Exception #"Can't define method not in protocol sci.host-protocols-test/Shape: nope"
                          (eval* "(defrecord T [] host/Shape (nope [_] 1))")))))

(deftest extend-test
  (doseq [form ["(extend-type T host/Shape (area [this] [(:a this) 1]))"
                "(extend-protocol host/Shape T (area [this] [(:a this) 1]))"
                "(extend T host/Shape {:area (fn [this] [(:a this) 1])})"]]
    (testing form
      (is (= [[1 1] [1 1] true true]
             (eval* (str "(defrecord T [a]) (def t (->T 1)) " form
                         "[(host/area t) (host/area (->T 1)) (satisfies? host/Shape t) (extends? host/Shape T)]"))))))
  (testing "a host class throws and leaves the host protocol unchanged"
    (doseq [form ["(extend-type String host/Shape (area [_] 1))"
                  "(extend-type Object host/Shape (area [_] 1))"
                  "(extend-type nil host/Shape (area [_] 1))"
                  "(extend-protocol host/Shape String (area [_] 1))"
                  "(extend String host/Shape {:area count})"]]
      (is (thrown-with-msg? Exception #"can only be extended to types created with deftype or defrecord in SCI"
                            (eval* form)) form))
    (is (thrown? IllegalArgumentException (area "abc"))))
  (testing "a type that implements the protocol in its body throws"
    (is (thrown-with-msg? Exception #"already directly implements"
                          (eval* "(defrecord T [] host/Shape (area [_] 1)) (extend-type T host/Shape (area [_] 2))")))))

(deftest missing-implementation-test
  (testing "a method left out throws, also if the host extended Object"
    (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :scaled of protocol: #'sci.host-protocols-test/Shape found for class: user.T"
                          (scaled* (eval* "(defrecord T [] host/Shape (area [_] 1)) (->T)") 1)))
    (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :describe"
                          (describe* (eval* "(deftype T [] host/WithObject) (->T)"))))
    (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :area"
                          (area* (eval* "(reify host/Shape)")))))
  (testing "a type without the protocol throws"
    (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :area"
                          (area* (eval* "(defrecord T []) (->T)"))))))

(deftest host-implementation-test
  (testing "a SCI type without the protocol uses the host implementation"
    (is (= :object (describe* (eval* "(deftype T []) (->T)"))))
    (is (= :object (describe* (eval* "(defrecord T []) (->T)"))))
    (is (= :object (describe* (eval* "(reify host/Shape)"))))
    (is (= :map (map-kind* (eval* "(defrecord T []) (->T)")))))
  (testing "the implementation of a SCI type goes before the host implementation"
    (is (= :sci (describe* (eval* "(defrecord T [] host/WithObject (describe [_] :sci)) (->T)"))))
    (is (= :sci (map-kind* (eval* "(defrecord T [] host/WithMap (map-kind [_] :sci)) (->T)")))))
  (testing "a host extension to SciRecord before the copy is kept"
    (is (= :host (prior* (eval* "(defrecord T []) (->T)"))))
    (is (= :sci (prior* (eval* "(defrecord T [] host/Prior (prior [_] :sci)) (->T)")))))
  (testing "host objects"
    (is (= [5 3 :object :nil]
           (eval* "[(host/area host/host-shape) (host/area 3) (host/describe \"s\") (host/describe nil)]"))))
  (testing "a host extension after the copy applies to SCI instances"
    (let [x (eval* "(defrecord T []) (->T)")]
      (extend-type Object Late (late [_] 1))
      (is (= 1 (late* x)))
      (extend-type clojure.lang.IPersistentMap Late (late [_] 2))
      (is (= 2 (late* x)))))
  (testing "a host extension after the copy is visible to SCI"
    (let [ctx (sci/init {:namespaces {'host {'LateClass (sci/copy-var LateClass host-ns)
                                             'late-class (sci/copy-var late-class host-ns)
                                             'late-class* (sci/copy-var* #'late-class host-ns)}}})]
      (extend-type String LateClass (late-class [s] [s]))
      (is (= [["a"] ["b"] true]
             (sci/eval-string* ctx "[(host/late-class \"a\") (host/late-class* \"b\") (satisfies? host/LateClass \"a\")]"))))))

(deftest host-code-test
  (let [[sq plain typ re ext] (eval* "(defrecord Sq [s] host/Shape (area [_] (* s s)))
                                      (defrecord Plain [])
                                      (deftype T [] host/Shape)
                                      (defrecord E []) (extend-type E host/Shape (area [_] 1))
                                      [(->Sq 3) (->Plain) (->T) (reify host/Shape) (->E)]")]
    (testing "clojure.core/satisfies? returns false for SCI instances"
      (is (= [false false false false false] (mapv #(satisfies? Shape %) [sq plain typ re ext]))))
    (testing "a host method called directly throws for a SCI instance"
      (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :area"
                            (area sq))))
    (testing "sci/satisfies?"
      (is (= [true false true true true] (mapv #(sci/satisfies? Shape %) [sq plain typ re ext])))
      (is (= [true true false false] (mapv #(sci/satisfies? Shape %) [(->HostShape 1) 3 "s" nil])))
      (is (= [true true] (mapv #(sci/satisfies? WithObject %) [plain nil]))))
    (testing "sci/satisfies? with a marker protocol"
      (is (= [true false]
             (mapv #(sci/satisfies? Marker %)
                   (eval* "(defrecord M [] host/Marker) [(->M) (reify host/Shape)]")))))
    (testing "sci/satisfies? with the value of a copied protocol var"
      (is (= [true false] (mapv #(sci/satisfies? @(get copied 'Shape) %) [sq plain]))))
    (testing "sci/satisfies? throws if the first argument is not a Clojure protocol"
      (doseq [x [nil :k String #'Shape {} (eval* "(defprotocol P) P")]]
        (is (thrown-with-msg? IllegalArgumentException #"Not a Clojure protocol"
                              (sci/satisfies? x sq)))))
    (testing "sci/satisfies? chooses between a method call and a field"
      (let [render (fn [x] (if (sci/satisfies? Shape x) (area* x) (:area x)))]
        (is (= [9 4] [(render sq) (render (eval* "(defrecord Duck [area]) (->Duck 4)"))]))))))

(deftest metadata-test
  (let [via-meta (fn [form]
                   (eval* (str "(host/via (with-meta " form " {'sci.host-protocols-test/via (fn [_] :meta)}))")))]
    (testing "an implementation in the body goes before metadata"
      (is (= :body (via-meta "(do (defrecord T [] host/ViaMeta (via [_] :body)) (->T))")))
      (is (= :reify (via-meta "(reify host/ViaMeta (via [_] :reify))"))))
    (testing "metadata goes before extend-type"
      (is (= :meta (via-meta "(do (defrecord T []) (extend-type T host/ViaMeta (via [_] :extend)) (->T))")))
      (is (= :meta (via-meta "(do (defrecord T []) (extend-type T host/ViaMeta) (->T))"))))
    (testing "metadata on an instance without an implementation"
      (is (= :meta (via-meta "(do (defrecord T []) (->T))")))))
  (testing "metadata is ignored without :extend-via-metadata"
    (is (= :extend (eval* "(defrecord T []) (extend-type T host/Shape (area [_] :extend))
                           (host/area (with-meta (->T) {'sci.host-protocols-test/area (fn [_] :meta)}))")))))

(defn via-wrapper [x] (via x))

(deftest host-call-via-metadata-test
  (let [user-meta "{'sci.host-protocols-test/via (fn [_] :meta)}"]
    (testing "a host method called directly on an instance of a type that implements the protocol"
      (is (= :body (via (eval* "(defrecord T [] host/ViaMeta (via [_] :body)) (->T)"))))
      (is (= :type (via (eval* "(deftype T [] host/ViaMeta (via [_] :type)) (->T)"))))
      (is (= :reify (via (eval* "(reify host/ViaMeta (via [_] :reify))"))))
      (is (= :extend (via (eval* "(defrecord T []) (extend-type T host/ViaMeta (via [_] :extend)) (->T)")))))
    (testing "a host fn that calls the method"
      (is (= :body (via-wrapper (eval* "(defrecord T [] host/ViaMeta (via [_] :body)) (->T)")))))
    (testing "a record keeps the implementation after assoc and with-meta"
      (is (= [:body :body :body :body]
             (mapv via (eval* "(defrecord T [a] host/ViaMeta (via [_] :body))
                               (let [t (->T 1)]
                                 [(assoc t :a 2) (with-meta t {:k 1}) (with-meta t nil) (vary-meta t assoc :k 1)])")))))
    (testing "an implementation in the body goes before metadata"
      (is (= :body (via (eval* (str "(defrecord T [] host/ViaMeta (via [_] :body)) (with-meta (->T) " user-meta ")"))))))
    (testing "metadata goes before extend-type"
      (is (= :meta (via (eval* (str "(defrecord T []) (extend-type T host/ViaMeta (via [_] :extend))
                                     (with-meta (->T) " user-meta ")"))))))
    (testing "an instance uses an implementation added with extend-type after vary-meta"
      (is (= :second (via (eval* "(defrecord T []) (extend-type T host/ViaMeta (via [_] :first))
                                  (def t (vary-meta (->T) assoc :k 1))
                                  (extend-type T host/ViaMeta (via [_] :second))
                                  t")))))
    (testing "an instance of a type without the protocol throws"
      (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :via"
                            (via (eval* "(defrecord T []) (->T)")))))
    (testing "clojure.core/satisfies? returns false and sci/satisfies? returns true"
      (let [x (eval* "(defrecord T [] host/ViaMeta (via [_] :body)) (->T)")]
        (is (= [false true] [(satisfies? ViaMeta x) (sci/satisfies? ViaMeta x)]))))
    (testing "the metadata of an instance holds the implementation"
      (is (= '[#{sci.host-protocols-test/via} #{sci.host-protocols-test/via :k} nil]
             (eval* "(defrecord T [] host/ViaMeta (via [_] :body))
                     (defrecord U [])
                     [(set (keys (meta (->T)))) (set (keys (meta (with-meta (->T) {:k 1})))) (meta (->U))]"))))
    (testing "the host protocol stays unchanged"
      (is (nil? (:impls ViaMeta))))))

(deftest copied-metadata-test
  (let [call (fn [s] (let [[x in-sci] (eval* (str "(defrecord T [] host/ViaMeta (via [_] :t))
                                                    (defrecord U [])
                                                    (let [x " s "]
                                                      [x (try (host/via x) (catch Exception _ :throws))])"))]
                       [(try (via x) (catch Exception _ :throws)) in-sci]))]
    (testing "metadata copied to a record without the protocol throws"
      (is (= [:throws :throws] (call "(with-meta (->U) (meta (->T)))"))))
    (testing "metadata copied to a record with extend-type calls the implementation of that record"
      (is (= [:u :u] (call "(do (extend-type U host/ViaMeta (via [_] :u)) (with-meta (->U) (meta (->T))))"))))
    (testing "metadata copied to a vector throws"
      (is (= [:throws :throws] (call "(with-meta [] (meta (->T)))"))))
    (testing "metadata read before a second extend-type calls the second implementation"
      (is (= [:second :second]
             (call "(do (extend-type U host/ViaMeta (via [_] :first))
                        (let [u (->U) m (meta u)]
                          (extend-type U host/ViaMeta (via [_] :second))
                          (with-meta u m)))"))))
    (testing "a reify with the metadata of another reify calls its own implementation"
      (is (= [:r2 :r2] (call "(with-meta (reify host/ViaMeta (via [_] :r2)) (meta (reify host/ViaMeta (via [_] :r1))))"))))
    (testing "a reify keeps its implementation after vary-meta"
      (is (= [:r :r] (call "(vary-meta (reify host/ViaMeta (via [_] :r)) assoc :k 1)"))))
    (testing "with-meta on a reify replaces the implementation for a host call"
      (is (= [:throws :r] (call "(with-meta (reify host/ViaMeta (via [_] :r)) {})")))
      (is (= [:meta :r] (call "(with-meta (reify host/ViaMeta (via [_] :r)) {'sci.host-protocols-test/via (fn [_] :meta)})"))))
    (testing "a method left out of the body throws"
      (let [x (eval* "(defrecord T [] host/ViaMetaObject (first-method [_] :t)) (->T)")]
        (is (= :t (first-method x)))
        (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :second-method"
                              (second-method x)))))
    (testing "a sorted map as metadata keeps its keys"
      (is (= {:a 1} (dissoc (eval* "(defrecord T [] host/ViaMeta (via [_] :t))
                                    (meta (with-meta (->T) (sorted-map :a 1)))")
                            'sci.host-protocols-test/via))))))

(deftest satisfies-test
  (is (= {:record true :type true :reify true :extended true :marker true
          :other-record false :other-type false :other-reify false
          :host-record true :host-extended true :host-none false :nil false
          :object true :nil-extended true}
         (eval* "(defrecord R [] host/Shape)
                 (deftype T [] host/Shape)
                 (defrecord E []) (extend-type E host/Shape)
                 (defrecord M [] host/Marker)
                 (defrecord NoR [])
                 (deftype NoT [])
                 {:record (satisfies? host/Shape (->R))
                  :type (satisfies? host/Shape (->T))
                  :reify (satisfies? host/Shape (reify host/Shape))
                  :extended (satisfies? host/Shape (->E))
                  :marker (satisfies? host/Marker (->M))
                  :other-record (satisfies? host/Shape (->NoR))
                  :other-type (satisfies? host/Shape (->NoT))
                  :other-reify (satisfies? host/Shape (reify host/Marker))
                  :host-record (satisfies? host/Shape host/host-shape)
                  :host-extended (satisfies? host/Shape 3)
                  :host-none (satisfies? host/Shape \"s\")
                  :nil (satisfies? host/Shape nil)
                  :object (satisfies? host/WithObject (->NoR))
                  :nil-extended (satisfies? host/WithObject nil)}"))))

(deftest extends-and-instance-test
  (is (= [true false true false]
         (eval* "(defrecord R [] host/Shape) (defrecord NoR [])
                 [(extends? host/Shape R) (extends? host/Shape NoR)
                  (extends? host/Shape (class 3)) (extends? host/Shape String)]")))
  (is (= [true true true false false]
         (eval* "(defrecord R [] host/Shape) (defrecord E []) (extend-type E host/Shape (area [_] 1))
                 [(instance? host/Shape (->R)) (instance? host/Shape (reify host/Shape))
                  (instance? host/Shape host/host-shape) (instance? host/Shape (->E))
                  (instance? host/Shape 3)]"))))

(deftest copy-test
  (testing "copying the method before the protocol"
    (let [m (sci/copy-var* #'method-first host-ns)
          p (sci/copy-var* #'MethodFirst host-ns)
          ctx (sci/init {:namespaces {'host {'method-first m 'MethodFirst p}}})]
      (is (= 1 (sci/eval-string* ctx "(defrecord T [] host/MethodFirst (method-first [_] 1)) (host/method-first (->T))")))))
  (testing "copying a private protocol"
    (let [ctx (sci/init {:namespaces {'host {'Private (sci/copy-var Private host-ns)
                                             'private-method (sci/copy-var private-method host-ns)}}})]
      (is (= 1 (sci/eval-string* ctx "(host/private-method (reify host/Private (private-method [_] 1)))")))))
  (testing "a var with :protocol metadata that is not a method var is copied as a plain value"
    (is (identical? renamed @(sci/copy-var* #'renamed host-ns)))
    (is (identical? renamed @(sci/copy-var renamed host-ns))))
  (testing "copying a SCI var"
    (is (= 1 @(sci/copy-var* (sci/new-var 'x 1) host-ns)))
    (is (= 1 @(get (sci/-copy-ns {'x {:var (sci/new-var 'x 1)}} host-ns) 'x))))
  (testing "copying a sorted map with string keys"
    (is (= {"a" 1} @(sci/copy-var string-keys host-ns)))
    (is (= {"a" 1} @(sci/copy-var* #'string-keys host-ns)))
    (is (= {"a" 1} @(get (sci/copy-ns sci.host-protocols-test host-ns {:exclude [host-ns copied]}) 'string-keys))))
  (testing "copy-ns"
    (let [ctx (sci/init {:namespaces {'host (sci/copy-ns sci.host-protocols-test host-ns {:exclude [host-ns copied]})}})]
      (is (= 1 (sci/eval-string* ctx "(defrecord T [] host/Shape (area [_] 1)) (host/area (->T))")))))
  (testing "copying and implementing keeps the host protocol unchanged"
    (let [before Shape]
      (sci/copy-var* #'Shape host-ns)
      (eval* "(defrecord T [] host/Shape (area [_] 1)) (deftype U [] host/Shape) (reify host/Shape)")
      (is (identical? before Shape))))
  (testing "copy-var keeps its options and metadata"
    (is (= 1 (sci/eval-string* (sci/init {:namespaces {'host {'surface (sci/copy-var area host-ns {:name 'surface})
                                                              'Shape (sci/copy-var Shape host-ns)}}})
                               "(host/surface (reify host/Shape (area [_] 1)))")))
    (is (= ["Shape doc" "Area doc"] (eval* "[(:doc (meta #'host/Shape)) (:doc (meta #'host/area))]")))))

(deftest contexts-test
  (testing "types with the same name in two contexts have their own implementation"
    (let [[a b] (for [n [1 2]]
                  (sci/eval-string* (new-ctx) (format "(defrecord T [] host/Shape (area [_] %s)) (->T)" n)))]
      (is (= [1 2] [(area* a) (area* b)]))))
  (testing "each context calls its own implementation"
    (doseq [form ["(defrecord T [] host/Shape (area [_] %1$s)) [(host/area (->T)) (->T)]"
                  "(defrecord T []) (extend-type T host/Shape (area [_] %1$s)) [(host/area (->T)) (->T)]"
                  "(let [x (reify host/Shape (area [_] %1$s))] [(host/area x) x])"]]
      (let [[[a x] [b y]] (mapv #(sci/eval-string* (new-ctx) (format form %)) [1 2])]
        (is (= [1 2 1 2] [a b (area* x) (area* y)]) form))))
  (testing "an implementation in one context does not apply to another"
    (eval* "(defrecord T [] host/Shape (area [_] 1))")
    (is (false? (eval* "(defrecord T []) (satisfies? host/Shape (->T))")))
    (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :area"
                          (area* (eval* "(defrecord T []) (->T)"))))))

(defn make-type [{:keys [methods protocols]}]
  (opts/default-reify-fn {:interfaces #{} :methods methods :protocols protocols}))

(deftest deftype-fn-test
  (let [ctx (sci/init {:namespaces {'host copied
                                    'x {'make make-type}}
                       :classes {'java.util.Map java.util.Map}
                       :deftype-fn (fn [_] {:constructor-fn 'x/make})})]
    (is (= [3 true]
           (sci/eval-string* ctx "(deftype T [n] java.util.Map host/Shape (area [_] n))
                                  [(host/area (->T 3)) (satisfies? host/Shape (->T 3))]")))))
