(ns is.simm.partial-cps.dual-mode-test
  "JVM side of the dual-mode foundation: async+sync honors sync? at runtime
   on BOTH platforms (literal sync? prunes the untaken arm at compile time),
   the CPS arm's continuations are multi-shot plain closures, the direct
   emitter is hygienic (aliased/qualified await erases; local shadowing
   respected; closures opaque; quotes untouched), and `all`/`async-expr?`
   behave."
  (:require [clojure.test :refer [deftest is testing]]
            [is.simm.partial-cps.async :as pa :refer [async async+sync all async-expr? await]]))

(deftest dual-honors-sync-on-jvm
  (testing "sync? true runs the direct arm and returns the plain value"
    (let [f (fn [x sync?] (async+sync sync? (+ 1 (await (async (* 2 x))))))]
      (is (= 7 (f 3 true)))))
  (testing "sync? false returns the CPS arm — an async expression — on the
            JVM too (the async arm is not a cljs-only capability)"
    (let [f (fn [x sync?] (async+sync sync? (+ 1 (await (async (* 2 x))))))
          e (f 3 false)
          r (atom nil)]
      (is (async-expr? e))
      (e #(reset! r %) #(reset! r [:err %]))
      (is (= 7 @r))))
  (testing "a LITERAL sync? prunes the untaken arm at compile time (no
            evaluation, no dead code)"
    ;; literal true → direct arm only; the async machinery is absent
    (is (= 5 (async+sync true (+ 2 3))))
    ;; non-literal sync? IS evaluated now (runtime dispatch — sound)
    (let [evals (atom 0)]
      (is (= 5 (async+sync (do (swap! evals inc) true) (+ 2 3))))
      (is (= 1 @evals)))))

(deftest continuations-are-multi-shot
  (testing "a continuation is a plain closure: an awaited expression that
            resolves TWICE runs the downstream body twice (amb/fork-replay/
            inference-style re-execution) — on the JVM"
    (let [runs (atom [])
          double-resolve (fn [res _rej] (res 1) (res 10))
          e (async+sync false
                        (let [v (await double-resolve)]
                          (swap! runs conj (+ v 100))
                          v))
          results (atom [])]
      (e #(swap! results conj %) #(swap! results conj [:err %]))
      (is (= [101 110] @runs) "downstream body ran once per resolution")
      (is (= [1 10] @results) "outer continuation delivered both completions"))))

(deftest strip-hygiene
  (testing "ALIASED await strips (the konserve/PSS bare-symbol strip missed this)"
    (is (= 42 (async+sync true (pa/await (async 42))))))
  (testing "fully-qualified await strips"
    (is (= 42 (async+sync true (is.simm.partial-cps.async/await (async 42))))))
  (testing "nested async+sync strips as same-mode"
    (is (= 10 (async+sync true (+ 1 (async+sync true (pa/await (async 9))))))))
  (testing "quoted forms are untouched"
    (is (= '(await x) (async+sync true (quote (await x))))))
  (testing "await inside a threading macro strips (macroexpansion parity)"
    (is (= 43 (async+sync true (-> (await (async 42)) inc))))))

(deftest lexical-shadowing
  (let [f (fn [sync?]
            (async+sync sync?
                        (let [await inc]
                          (await (pa/await (async 41))))))
        result (atom nil)]
    (is (= 42 (f true)))
    ((f false) #(reset! result %) #(reset! result %))
    (is (= 42 @result))))

(deftest closures-are-opaque
  (testing "a bare breakpoint inside a fn literal is a compile-time error in
            the dual macro (it could never suspend — closures are opaque)"
    (is (thrown? Exception
                 (eval '(is.simm.partial-cps.async/async+sync true
                                                              ((fn [x] (is.simm.partial-cps.async/await x)) 1))))))
  (testing "…and in the plain async macro too"
    (is (thrown? Exception
                 (eval '(is.simm.partial-cps.async/async
                         ((fn [x] (is.simm.partial-cps.async/await x)) 1))))))
  (testing "a fn CONSTRUCTING an async expression is a value and legal"
    (let [make (async+sync true (fn [x] (async (inc (await (async x))))))
          r (atom nil)]
      ((make 41) #(reset! r %) #(reset! r [:err %]))
      (is (= 42 @r))))
  (testing "a fn self-named await does not false-positive the scan"
    (is (fn? (async+sync true (fn await [x] x))))))

(deftest special-form-edges
  (testing "(. obj (method args)) member position is not call position"
    (is (= "bc" (async+sync true (. "abc" (substring (await (async 1))))))))
  (testing "case with seq-shaped test constants compiles and strips"
    (is (= :a (async+sync true (case (await (async 1)) (1 2) :a :b)))))
  (testing "KEYWORD-dispatch case keeps its imap type through the walk
            (a plain {} rebuild misdispatches the compiled hash case*)"
    (is (= [:add :retract :other]
           (async+sync true
                       (mapv (fn [op] (case op
                                        :db/add :add
                                        :db/retract :retract
                                        :other))
                             [:db/add :db/retract :db/x]))))
    (is (= :add (async+sync true (case (await (async :db/add))
                                   :db/add :add
                                   :db/retract :retract
                                   :other)))))
  (testing "a local catch name leaves a qualified breakpoint available"
    (let [f (fn [sync?]
              (async+sync sync?
                          (try (throw (Exception. "boom"))
                               (catch Exception await
                                 (pa/await (async (ex-message await)))))))
          result (atom nil)]
      (is (= "boom" (f true)))
      ((f false) #(reset! result %) #(reset! result %))
      (is (= "boom" @result)))))

(deftest all-on-jvm
  (testing "empty input resolves []"
    (let [r (atom ::pending)]
      ((all []) (fn [v] (reset! r v)) (fn [e] (reset! r [:err e])))
      (is (= [] @r))))
  (testing "warm branches resolve synchronously, in order"
    (let [r (atom ::pending)]
      ((all [(async 1) (async 2) (async 3)])
       (fn [v] (reset! r v)) (fn [e] (reset! r [:err e])))
      (is (= [1 2 3] @r))))
  (testing "first error rejects; result never resolves"
    (let [r (atom ::pending)]
      ((all [(async 1) (async (throw (ex-info "boom" {}))) (async 3)])
       (fn [v] (reset! r [:resolved v]))
       (fn [e] (reset! r [:err (ex-message e)])))
      (is (= [:err "boom"] @r))))
  (testing "each expr invoked exactly once"
    (let [invocations (atom 0)
          expr (fn [resolve _reject] (swap! invocations inc) (resolve 1) nil)
          r (atom ::pending)]
      ((all [expr expr]) (fn [v] (reset! r v)) (fn [_] nil))
      (is (= [1 1] @r))
      (is (= 2 @invocations)))))

(deftest marker
  (is (async-expr? (async 42)))
  (is (async-expr? (all [(async 1)])))
  (is (not (async-expr? (fn [a b] (a 1)))))
  (is (not (async-expr? 42)))
  (is (not (async-expr? nil))))
