(ns is.simm.partial-cps.breakpoint-form-test
  "A breakpoint handler receives the call form, with its source position."
  (:require [clojure.test :refer [deftest is]]
            [is.simm.partial-cps.async :as async]
            [is.simm.partial-cps.ioc :as ioc]
            [is.simm.partial-cps.runtime :as runtime]))

(defn here
  "Breakpoint: evaluates to [line column] of its own call site."
  [& _]
  (throw (ex-info "here called outside of cps" {})))

(defn here-handler [ctx r _e]
  (let [{:keys [line column]} (meta (:form ctx))]
    (fn [_args] `(~r [~line ~column]))))

(defmacro positions [& body]
  (let [r (gensym) e (gensym)
        params {:r r :e e :env &env :breakpoints {`here `here-handler}}]
    `(let [result# (volatile! nil)
           ~r (fn [v#] (vreset! result# v#))
           ~e (fn [t#] (throw t#))]
       (loop [x# ~(ioc/invert params (cons 'do body))]
         (when (instance? is.simm.partial_cps.runtime.Thunk x#)
           (recur ((.-f ^is.simm.partial_cps.runtime.Thunk x#)))))
       @result#)))

(deftest the-handler-sees-where-each-call-is
  (let [[a b c] (positions
                 (let [first-site (here)
                       branch (if (odd? 1)
                                (here)
                                (here))]
                   [first-site branch (when true (here))]))]
    (is (every? (fn [[line column]] (and (pos-int? line) (pos-int? column))) [a b c]))
    (is (= 3 (count (distinct [a b c]))) "three call sites, three positions")))

(defmacro async-with-offers [& body]
  (let [r (gensym "resolve")
        e (gensym "reject")
        params {:r r :e e :env &env :breakpoints async/breakpoints
                :statement-offer (fn [_ _] (fn [[operation]] `(~operation)))}]
    `(fn [~r ~e]
       (async/with-trampoline ~(ioc/invert params (cons 'do body))))))

(deftest eager-statement-offers-share-loop-suffix-across-suspension
  (let [events (atom [])
        parked (promise)
        finished (promise)
        operation (fn [i]
                    (swap! events conj [:arg i])
                    (fn
                      ([] (swap! events conj [:offer i]) (zero? i))
                      ([resolve _] (swap! events conj [:ordinary i]) (deliver parked resolve))))
        run (async-with-offers
             (dotimes [i 2]
               (do (async/await (operation i))
                   (swap! events conj [:suffix i])))
             :done)]
    (run #(deliver finished %) #(deliver finished %))
    (let [resume (deref parked 1000 nil)]
      (is (= [[:arg 0] [:offer 0] [:suffix 0] [:arg 1] [:offer 1] [:ordinary 1]] @events))
      (is (not (realized? finished)))
      (is (ifn? resume))
      (when resume (resume :unused)))
    (is (= :done (deref finished 1000 nil)))
    (is (= [:suffix 1] (peek @events)))))

(deftest offered-loop-has-one-lowered-suffix
  ;; Inspect the emitted program as well as its behavior. A duplicated loop
  ;; tail can run exactly once and still be compiled in two different scopes.
  (let [program (macroexpand-1
                 `(async-with-offers
                   (loop [i# 0]
                     (when (< i# 2)
                       (async/await ~'operation)
                       (~'record-step i#)
                       (recur (inc i#))))))]
    (is (= 1 (count (filter #{'record-step} (tree-seq coll? seq program)))))))

(deftest statement-offers-exclude-results-and-suspending-arguments
  (let [events (atom [])
        argument (fn [_ reject] (reject (ex-info "argument rejected" {})))
        op (fn ([resolve _] (resolve :ordinary))
             ([] (throw (ex-info "unexpected offer" {}))))
        run (async-with-offers
             (try
               (async/await (async/await argument))
               (swap! events conj :unreachable)
               (catch clojure.lang.ExceptionInfo ex (swap! events conj (ex-message ex))))
             (async/await op))]
    (is (= :ordinary (run identity identity)))
    (is (= ["argument rejected"] @events))))

(defmacro unique-site []
  (list 'quote (gensym "site")))

(deftest offer-and-refusal-use-the-same-macro-expansion
  (let [operation (fn [admitted?]
                    (fn ([] admitted?)
                      ([resolve _] (resolve :unused))))
        run (fn [admitted?]
              ((async-with-offers
                (async/await (operation admitted?))
                (unique-site))
               identity identity))]
    (is (symbol? (run true)))
    (is (= (run true) (run false)))))

(deftest long-statement-offer-chains-compile
  (let [op (fn ([] true) ([resolve _] (resolve nil)))
        form `(fn [~'op] (async-with-offers ~@(repeat 192 `(async/await ~'op)) :done))]
    (is (= :done (((eval form) op) identity identity)))))

(def ^:dynamic *managed-value* :outer)
(def ^:dynamic *plain-value* :outer)

(defn restore-managed-value [value _]
  [:restored value])

(ioc/register-binding-scope! `*managed-value* `identity `restore-managed-value)

(deftest an-active-scope-adapter-keeps-its-continuation
  (let [events (atom [])
        operation (fn
                    ([] (swap! events conj :offer) true)
                    ([resolve _] (swap! events conj :ordinary) (resolve nil)))
        run (async-with-offers
             (binding [*managed-value* :inner]
               (async/await operation)
               *managed-value*))]
    (is (= [:restored :inner] (run identity #(throw %))))
    (is (= [:ordinary] @events))
    (is (= :outer *managed-value*))))

(deftest a-loop-in-a-binding-shares-its-resume-path
  (let [run (fn [admit?]
              (let [operation (fn ([] admit?) ([resolve _] (resolve nil)))]
                ((async-with-offers
                  (binding [*plain-value* :inner]
                    (loop [i 0 seen []]
                      (if (< i 2)
                        (do (async/await operation)
                            (recur (inc i) (conj seen *plain-value*)))
                        [seen *plain-value*]))))
                 identity #(throw %))))]
    (is (= (run false) (run true)))
    (is (= :outer *plain-value*))))

(deftest offers-can-resume-a-loop-across-a-try-boundary
  (let [operation (fn ([] true) ([resolve _] (resolve nil)))
        from-body (async-with-offers
                   (loop [i 0]
                     (if (< i 2)
                       (try (async/await operation)
                            (recur (inc i)))
                       i)))
        from-catch (async-with-offers
                    (loop [i 0]
                      (if (< i 2)
                        (try (async/await operation)
                             (throw (ex-info "Use the catch" {}))
                             (catch clojure.lang.ExceptionInfo _
                               (async/await operation)
                               (recur (inc i))))
                        i)))]
    (is (= 2 (from-body identity #(throw %))))
    (is (= 2 (from-catch identity #(throw %))))))

(deftest recur-operands-run-in-the-iteration-error-scope
  (let [run (fn [admit?]
              (let [events (atom [])
                    operation (fn ([] admit?) ([resolve _] (resolve nil)))
                    fail (fn [] (swap! events conj :operand) (throw (ex-info "Bad operand" {})))
                    body (async-with-offers
                          (try
                            (loop [i 0]
                              (if (zero? i)
                                (do (async/await operation) (recur (fail)))
                                i))
                            (catch clojure.lang.ExceptionInfo _ :caught)
                            (finally (swap! events conj :cleanup))))]
                [(body identity #(throw %)) @events]))]
    (is (= [:caught [:operand :cleanup]] (run false) (run true)))))

(defmacro conditional-site []
  (if (:suspend (meta &form))
    (with-meta `(here) {:line 42 :column 7})
    :plain))

(deftest equal-forms-can-expand-to-different-effects
  (is (= [42 7] (positions (conditional-site) ^:suspend (conditional-site))))
  (is (= :plain (positions ^:suspend (conditional-site) (conditional-site)))))

(defmacro env-site []
  (if (contains? &env 'x) `(here) :plain))

(deftest reused-form-is-analyzed-in-its-lexical-environment
  (binding [*ns* (the-ns 'is.simm.partial-cps.breakpoint-form-test)]
    (let [form '(env-site)
          ctx {:breakpoints {`here `here-handler}
               :expansion-cache (atom {}) :breakpoint-cache (atom {})}]
      (is (not (ioc/has-breakpoints? form (assoc ctx :env {}))))
      (is (ioc/has-breakpoints? form (assoc ctx :env {'x {}})))
      (is (not (ioc/has-breakpoints? form (assoc ctx :env {})))))))

(deftest discovery-and-lowering-share-the-bound-macro-expansion
  (binding [*ns* (the-ns 'is.simm.partial-cps.breakpoint-form-test)]
    (let [seen (atom [])
          expand ioc/expand-macro]
      (with-redefs [ioc/expand-macro
                    (fn [form env]
                      (when (= '(env-site) form)
                        (swap! seen conj (contains? env 'x)))
                      (expand form env))]
        (ioc/invert {:env {} :breakpoints {`here `here-handler}
                     :r (gensym) :e (gensym)}
                    '(let* [x 1 y (env-site)] y)))
      (is (= [true] @seen)))))

(defmacro jvm-type [sym]
  (when-let [^clojure.lang.Compiler$LocalBinding b (get &env sym)]
    (when (.hasJavaClass b)
      (.getName (.getJavaClass b)))))

(defn- inspect-string [^String s]
  [(jvm-type s) s])

(deftest jvm-descriptors-belong-to-the-host-compiler
  (let [^String outer "outer"]
    (is (= "java.lang.String" (positions (jvm-type outer)))))
  (doseq [[form locals] [['(let [^String s "x"] (jvm-type s)) '#{s}]
                         ['(let [s "x"] (fn [] (jvm-type s))) '#{s}]
                         ['(fn [s & more] (jvm-type s)) '#{s more}]]]
    (binding [*ns* (the-ns 'is.simm.partial-cps.breakpoint-form-test)]
      (let [failure (try
                      (ioc/invert {:env {} :breakpoints async/breakpoints :r 'ok :e 'err} form)
                      nil
                      (catch clojure.lang.ExceptionInfo e e))]
        (is (= ::ioc/macro-cast (:type (ex-data failure))))
        (is (= 'jvm-type (:macro (ex-data failure))))
        (is (= locals (:locals (ex-data failure))))
        (is (instance? ClassCastException (some-> failure ex-cause)))))))

(deftest host-helper-across-continuation-splits
  (let [resume (atom nil)
        park (fn [ok _] (reset! resume ok))
        result (promise)
        task (async/async
              (let [s (async/await park)
                    _ (async/await park)
                    _ (async/await park)
                    _ (async/await park)]
                (inspect-string s)))]
    (task #(deliver result %) #(deliver result %))
    (doseq [v ["x" nil nil nil]]
      (let [k @resume]
        (reset! resume nil)
        (is (not (realized? result)))
        (k v)))
    (is (= ["java.lang.String" "x"] (deref result 1000 :timeout)))))

(defmacro fail-expansion [calls cause]
  (swap! calls inc)
  (throw cause))

(deftest macro-errors-are-never-retried
  (doseq [[env cause] [[{'x true} (ex-info "user error" {})]
                       [{} (ClassCastException. "unrelated")]
                       [{'x true} (ClassCastException. "with locals")]]]
    (let [calls (atom 0)
          failure (try (ioc/expand-macro (list `fail-expansion calls cause) env)
                       (catch Exception e e))]
      (is (identical? cause (if (= ::ioc/macro-cast (:type (ex-data failure)))
                              (ex-cause failure)
                              failure)))
      (is (= 1 @calls)))))

(deftest caching-does-not-force-quoted-data
  (let [data (lazy-seq (throw (ex-info "realized quoted data" {})))
        form (list 'quote data)]
    (is (not (ioc/has-breakpoints? form {:env {} :breakpoints {}
                                         :breakpoint-cache (atom {})})))
    (is (not (realized? data)))))
