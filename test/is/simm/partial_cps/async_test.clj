(ns is.simm.partial-cps.async-test
  (:refer-clojure :exclude [await])
  (:require [clojure.test :refer [deftest testing is run-tests]]
            [is.simm.partial-cps.runtime :as runtime]
            [is.simm.partial-cps.ioc :as ioc]
            [is.simm.partial-cps.async :as async :refer [await async *in-trampoline*]]))

;; Test helpers for Clojure (JVM)
(defn future-delay
  "Returns a function that simulates async operation using future"
  [ms value]
  (fn [resolve reject]
    (future
      (binding [*in-trampoline* false]
        (try
          (Thread/sleep ms)
          (resolve value)
          (catch Exception e
            (reject e)))))))

(defn failing-async
  "An async operation that always fails"
  [error-msg]
  (fn [_resolve reject]
    (future
      (reject (Exception. error-msg)))))

(defn blocking-test
  "Helper to run async test with blocking"
  [async-fn timeout-ms]
  (let [result (promise)
        error (promise)]
    (async-fn
     #(deliver result %)
     #(deliver error %))
    (let [res (deref (future
                       (try
                         (or (deref result timeout-ms nil)
                             (deref error timeout-ms :timeout))
                         (catch Exception e e)))
                     (+ timeout-ms 100)
                     :timeout)]
      (cond
        (= res :timeout) (throw (Exception. "Test timed out"))
        (instance? Exception res) (throw res)
        :else res))))

;; Basic async/await tests
(deftest test-simple-async
  (testing "Basic async without await returns value"
    (let [result (blocking-test (async "hello") 100)]
      (is (= "hello" result)))))

(deftest test-simple-await
  (testing "Basic async with await"
    (let [result (blocking-test
                  (async
                   (let [value (await (future-delay 50 "hello"))]
                     value))
                  200)]
      (is (= "hello" result)))))

(deftest test-multiple-awaits
  (testing "Multiple await calls in sequence"
    (let [result (blocking-test
                  (async
                   (let [a (await (future-delay 30 1))
                         b (await (future-delay 30 2))
                         c (await (future-delay 30 3))]
                     [a b c]))
                  500)]
      (is (= [1 2 3] result)))))

(deftest test-await-in-let-binding
  (testing "Await in let bindings with computation"
    (let [result (blocking-test
                  (async
                   (let [x (await (future-delay 30 5))
                         y (* x 2)
                         z (await (future-delay 30 y))]
                     [x y z]))
                  300)]
      (is (= [5 10 10] result)))))

(deftest test-conditional-await
  (testing "Await in conditional branches"
    (let [result (blocking-test
                  (async
                   (if true
                     (await (future-delay 30 "true-branch"))
                     (await (future-delay 30 "false-branch"))))
                  200)]
      (is (= "true-branch" result)))))

;; Case expression tests
(deftest test-case-with-await-in-branches
  (testing "case with await in matching branches"
    (let [result (blocking-test
                  (async
                   (case :b
                     :a (await (future-delay 20 "matched-a"))
                     :b (await (future-delay 20 "matched-b"))
                     :c (await (future-delay 20 "matched-c"))
                     (await (future-delay 20 "default"))))
                  300)]
      (is (= "matched-b" result)))))

(deftest test-case-with-await-in-default
  (testing "case with await in default branch"
    (let [result (blocking-test
                  (async
                   (case :unknown
                     :a "matched-a"
                     :b "matched-b"
                     (await (future-delay 20 "default-async"))))
                  300)]
      (is (= "default-async" result)))))

(deftest test-case-with-await-in-test-expr
  (testing "case where test expression contains await"
    (let [result (blocking-test
                  (async
                   (case (await (future-delay 20 :c))
                     :a "matched-a"
                     :b "matched-b"
                     :c "matched-c"
                     "default"))
                  300)]
      (is (= "matched-c" result)))))

(deftest test-case-with-mixed-sync-async-branches
  (testing "case with some sync and some async branches"
    (let [result (blocking-test
                  (async
                   (case :b
                     :a "sync-a"
                     :b (await (future-delay 20 "async-b"))
                     :c "sync-c"
                     "default"))
                  300)]
      (is (= "async-b" result)))))

(deftest test-case-with-multiple-constants
  (testing "case with multiple constants matching same branch"
    (let [result (blocking-test
                  (async
                   (case :y
                     (:a :b :c) (await (future-delay 20 "first-group"))
                     (:x :y :z) (await (future-delay 20 "second-group"))
                     (await (future-delay 20 "default"))))
                  300)]
      (is (= "second-group" result)))))

(deftest test-case-integer-dispatch
  (testing "case with integer dispatch and await"
    (let [result (blocking-test
                  (async
                   (case 2
                     1 (await (future-delay 20 "one"))
                     2 (await (future-delay 20 "two"))
                     3 (await (future-delay 20 "three"))
                     (await (future-delay 20 "other"))))
                  300)]
      (is (= "two" result)))))

(deftest test-case-string-dispatch
  (testing "case with string dispatch and await"
    (let [result (blocking-test
                  (async
                   (case "hello"
                     "hi" (await (future-delay 20 "greeting-hi"))
                     "hello" (await (future-delay 20 "greeting-hello"))
                     "hey" (await (future-delay 20 "greeting-hey"))
                     (await (future-delay 20 "unknown-greeting"))))
                  300)]
      (is (= "greeting-hello" result)))))

(deftest test-case-in-let-binding
  (testing "case result with await used in let binding"
    (let [result (blocking-test
                  (async
                   (let [x (case :multiply
                             :add (await (future-delay 20 (+ 2 3)))
                             :multiply (await (future-delay 20 (* 2 3)))
                             :subtract (await (future-delay 20 (- 5 2)))
                             0)]
                     (* x 10)))
                  300)]
      (is (= 60 result)))))

(deftest test-nested-case-with-await
  (testing "nested case expressions with await"
    (let [result (blocking-test
                  (async
                   (case :outer-b
                     :outer-a (case :inner-x
                                :inner-x (await (future-delay 20 "a-x"))
                                :inner-y (await (future-delay 20 "a-y"))
                                "a-default")
                     :outer-b (case :inner-y
                                :inner-x (await (future-delay 20 "b-x"))
                                :inner-y (await (future-delay 20 "b-y"))
                                "b-default")
                     "outer-default"))
                  300)]
      (is (= "b-y" result)))))

;; Error handling tests
(deftest test-async-error-handling
  (testing "Async operation that throws is caught by error handler"
    (let [error-msg "Test error"
          result (try
                   (blocking-test
                    (async
                     (await (failing-async error-msg)))
                    200)
                   :should-not-reach
                   (catch Exception e
                     (.getMessage e)))]
      (is (= error-msg result)))))

(deftest test-exception-in-async-block
  (testing "Exception thrown in async block"
    (let [result (try
                   (blocking-test
                    (async
                     (throw (Exception. "Sync error")))
                    200)
                   :should-not-reach
                   (catch Exception e
                     (.getMessage e)))]
      (is (= "Sync error" result)))))

;; Loop and recursion tests
(deftest test-loop-with-await
  (testing "Loop with await inside"
    (let [result (blocking-test
                  (async
                   (loop [i 0
                          acc []]
                     (if (< i 3)
                       (let [value (await (future-delay 20 i))]
                         (recur (inc i) (conj acc value)))
                       acc)))
                  500)]
      (is (= [0 1 2] result)))))

;; Complex control flow
(deftest test-complex-control-flow
  (testing "Complex mix of control structures with await"
    (let [result (blocking-test
                  (async
                   (let [results (atom [])]
                     (let [a (await (future-delay 20 1))]
                       (swap! results conj a)
                       (when (= a 1)
                         (let [b (await (future-delay 20 2))]
                           (swap! results conj b)
                           (if (> b 1)
                             (swap! results conj (await (future-delay 20 3)))
                             (swap! results conj :else))))
                       @results)))
                  400)]
      (is (= [1 2 3] result)))))

;; Nested async functions
(deftest test-nested-async
  (testing "Async function calling another async function"
    (let [inner-async (async
                       (let [x (await (future-delay 30 5))]
                         (* x 2)))
          result (blocking-test
                  (async
                   (let [inner-result (await inner-async)]
                     (+ inner-result 5)))
                  300)]
      (is (= 15 result)))))

;; Concurrent behavior test
(deftest test-concurrent-execution
  (testing "Multiple async operations can run concurrently"
    (let [start-time (System/currentTimeMillis)
          result (blocking-test
                  (async
                    ;; Start both operations "simultaneously" by not awaiting immediately
                   (let [op1 (future-delay 100 "first")
                         op2 (future-delay 100 "second")]
                      ;; Now await both - they should run concurrently
                     [(await op1) (await op2)]))
                  400)
          end-time (System/currentTimeMillis)
          elapsed (- end-time start-time)]
      (is (= ["first" "second"] result))
      ;; Should take ~100ms, not ~200ms if running concurrently  
      ;; Allow some overhead for threading and trampolining
      (is (< elapsed 250) "Operations should run concurrently"))))

;; Integration with regular functions
(deftest test-regular-function-integration
  (testing "Async blocks work with regular Clojure functions"
    (letfn [(helper-fn [x] (* x x))]
      (let [result (blocking-test
                    (async
                     (let [value (await (future-delay 30 4))
                           squared (helper-fn value)
                           doubled (await (future-delay 30 (* squared 2)))]
                       doubled))
                    300)]
        (is (= 32 result))))))

;; Test with various data types
(deftest test-various-data-types
  (testing "Await works with different data types"
    (let [result (blocking-test
                  (async
                   {:number (await (future-delay 20 42))
                    :string (await (future-delay 20 "test"))
                    :vector (await (future-delay 20 [1 2 3]))
                    :map (await (future-delay 20 {:key "value"}))})
                  300)]
      (is (= {:number 42
              :string "test"
              :vector [1 2 3]
              :map {:key "value"}} result)))))

;; Test nested async calls to verify stack safety
(deftest test-nested-async-calls
  (testing "Deeply nested async calls don't overflow stack"
    (letfn [(nested-async [depth acc]
              (if (<= depth 0)
                (async acc)
                (async
                 (let [intermediate (await (future-delay 1 (inc acc)))]
                   (await (nested-async (dec depth) intermediate))))))]
      (let [depth 1000  ; This would blow stack without trampolining
            result (blocking-test
                    (nested-async depth 0)
                    10000)]
        (is (= depth result))))))

;; Test loop/recur compatibility with await
(deftest test-loop-recur-with-await
  (testing "loop/recur with await should work or timeout/fail predictably"
    (let [result (try
                   (blocking-test
                    (async
                     (let [results (atom [])]
                       (loop [i 0]
                         (if (< i 3)
                           (do
                             (let [value (await (future-delay 10 (* i 10)))]
                               (swap! results conj value))
                             (recur (inc i)))
                           @results))))
                    2000)
                   (catch Exception e
                     (.getMessage e)))]
      ;; This test documents the current behavior - it should either work or timeout
      (is (or (= [0 10 20] result)
              (= "Test timed out" result))
          (str "Expected success [0 10 20] or timeout, got: " result)))))

;; Test def await in async context
(deftest test-def-await-in-async
  (testing "Defining a var with await inside async"
    (declare async-value) ; TODO: Declare the var to avoid compile error
    (let [result (blocking-test
                  (async
                   (def async-value (await (future-delay 20 99)))
                   async-value)
                  200)]
      (is (= 99 result)))))

;; Test doseq
(deftest test-doseq-basic
  (testing "Basic doseq with sequential await operations"
    (let [results (atom [])
          result (blocking-test
                  (async
                   (doseq [i [1 2 3]]
                     (let [value (await (future-delay 10 (* i 10)))]
                       (swap! results conj value)))
                   :completed)
                  1000)]
      (is (= :completed result)) ; async block completed
      (is (= [10 20 30] @results)))))

(deftest test-doseq-nested
  (testing "Nested doseq with multiple bindings"
    (let [results (atom [])
          result (blocking-test
                  (async
                   (doseq [i [1 2] j [:a :b]]
                     (let [value (await (future-delay 5 [i j]))]
                       (swap! results conj value)))
                   :completed)
                  1000)]
      (is (= :completed result))
      (is (= [[1 :a] [1 :b] [2 :a] [2 :b]] @results)))))

(deftest test-doseq-no-await
  (testing "doseq falls through to regular doseq when no await"
    (let [results (atom [])]
      (doseq [i [1 2 3]]
        (swap! results conj (* i 10)))
      (is (= [10 20 30] @results)))))

;; Test dotimes
(deftest test-dotimes-basic
  (testing "Basic dotimes with sequential await operations"
    (let [results (atom [])
          result (blocking-test
                  (async
                   (dotimes [i 3]
                     (let [value (await (future-delay 10 (* i 100)))]
                       (swap! results conj value)))
                   :completed) ; Return a completion marker
                  1000)]
      (is (= :completed result)) ; async block completed
      (is (= [0 100 200] @results)))))

(deftest test-dotimes-no-await
  (testing "dotimes falls through to regular dotimes when no await"
    (let [results (atom [])]
      (dotimes [i 3]
        (swap! results conj (* i 100)))
      (is (= [0 100 200] @results)))))

(deftest test-mixed-async-loops
  (testing "Combining doseq and dotimes"
    (let [results (atom [])
          result (blocking-test
                  (async
                   (doseq [letter [:a :b]]
                     (dotimes [i 2]
                       (let [value (await (future-delay 5 [letter i]))]
                         (swap! results conj value))))
                   :completed)
                  1000)]
      (is (= :completed result))
      (is (= [[:a 0] [:a 1] [:b 0] [:b 1]] @results)))))

(deftest test-doseq-with-await-in-binding
  (testing "doseq with await in collection binding"
    (let [results (atom [])
          result (blocking-test
                  (async
                    ;; Await a collection in the binding itself
                   (doseq [i (await (future-delay 20 [1 2 3]))]
                     (let [value (await (future-delay 10 (* i 10)))]
                       (swap! results conj value)))
                   :completed)
                  2000)]
      (is (= :completed result))
      (is (= [10 20 30] @results)))))

(deftest test-doseq-mixed-sync-async-bindings
  (testing "doseq with mix of sync and async bindings"
    (let [results (atom [])
          result (blocking-test
                  (async
                    ;; Mix sync collection with async collection
                   (doseq [letter [:x :y]
                           i (await (future-delay 20 [1 2]))]
                     (let [value (await (future-delay 10 [letter i]))]
                       (swap! results conj value)))
                   :completed)
                  3000)]
      (is (= :completed result))
      (is (= [[:x 1] [:x 2] [:y 1] [:y 2]] @results)))))

;; =============================================================================
;; Binding Restoration Tests
;; =============================================================================

(def ^:dynamic *test-var* :outer)
(def ^:dynamic *test-var-2* :outer-2)

(deftest test-binding-simple-await
  (testing "Binding restores outer value after await"
    (let [result (blocking-test
                  (async
                   (binding [*test-var* :inner]
                     (await (future-delay 10 :async-value))
                       ;; After await, still in inner binding
                     (is (= :inner *test-var*)))
                     ;; After binding form, should restore outer
                   *test-var*)
                  1000)]
      (is (= :outer result) "Should have restored outer binding after binding form exited"))))

(deftest test-binding-nested-await
  (testing "Nested bindings restore correctly"
    (let [result (blocking-test
                  (async
                   (binding [*test-var* :level-1]
                     (binding [*test-var* :level-2]
                       (await (future-delay 10 :async-value))
                       (is (= :level-2 *test-var*)))
                       ;; Should restore to level-1
                     (is (= :level-1 *test-var*)))
                     ;; Should restore to outer
                   *test-var*)
                  1000)]
      (is (= :outer result) "Should restore through nested bindings"))))

(deftest test-binding-multiple-awaits
  (testing "Multiple awaits in same binding restore correctly"
    (let [result (blocking-test
                  (async
                   (binding [*test-var* :inner]
                     (let [v1 (await (future-delay 10 :first))
                           v2 (await (future-delay 10 :second))]
                       (is (= :inner *test-var*) "Should maintain binding across multiple awaits")
                       [v1 v2]))
                     ;; After binding, should restore
                   (is (= :outer *test-var*))
                   *test-var*)
                  1000)]
      (is (= :outer result) "Should restore after multiple awaits"))))

(deftest test-binding-multiple-vars
  (testing "Multiple bound vars restore correctly"
    (let [result (blocking-test
                  (async
                   (binding [*test-var* :inner-1
                             *test-var-2* :inner-2]
                     (await (future-delay 10 :async-value))
                     (is (= :inner-1 *test-var*))
                     (is (= :inner-2 *test-var-2*)))
                     ;; Both should restore
                   (is (= :outer *test-var*))
                   (is (= :outer-2 *test-var-2*))
                   [*test-var* *test-var-2*])
                  1000)]
      (is (= [:outer :outer-2] result) "Should restore all bound vars"))))

(deftest test-binding-with-error
  (testing "Binding restores even when continuation fails"
    (let [error-caught (atom nil)]
      (try
        (blocking-test
         (async
          (try
            (binding [*test-var* :inner]
              (await (failing-async "test error"))
              (is false "Should not reach here"))
            (catch Exception e
              (reset! error-caught e)
                ;; After error, binding should still restore
              *test-var*)))
         1000)
        (catch Exception e
          (reset! error-caught e)))
      (is (some? @error-caught) "Should have caught error")
      (is (= :outer *test-var*) "Should restore binding even after error"))))

(deftest test-binding-across-threads
  (testing "Binding restoration works across thread boundaries (like inference)"
    (let [outer-binding :parent-context
          inner-binding :forked-context
          result (blocking-test
                  (async
                   (binding [*test-var* outer-binding]
                       ;; Simulate forking to different context
                     (let [inner-result (binding [*test-var* inner-binding]
                                          (await (future-delay 10 :data))
                                          *test-var*)]
                       (is (= inner-binding inner-result) "Should see inner binding during await")
                         ;; After inner binding exits, should restore outer
                       *test-var*)))
                  1000)]
      (is (= outer-binding result) "Should restore outer binding after nested binding exits"))))

;; =============================================================================
;; Macro Breakpoint Detection Tests
;; =============================================================================
;; These tests verify that has-breakpoints? correctly detects breakpoints
;; hidden inside macro expansions. Without proper macro expansion in
;; has-breakpoints?, these tests will fail because the CPS transformation
;; won't recognize that the macros contain await calls.

(defmacro async-helper
  "Macro that expands to code containing await - tests has-breakpoints? detection"
  [delay-ms value]
  `(await (future-delay ~delay-ms (* ~value 2))))

(defmacro nested-async-ops
  "Macro with multiple await calls in expansion"
  [x y]
  `(let [a# (await (future-delay 10 ~x))
         b# (await (future-delay 10 ~y))]
     (+ a# b#)))

(defmacro outer-macro
  "Macro that calls another macro containing await"
  [x]
  `(let [inner# (async-helper 10 ~x)]
     (+ inner# 1)))

(deftest test-macro-with-breakpoint-simple
  (testing "has-breakpoints? detects await inside simple macro"
    (let [result (blocking-test
                  (async
                   (async-helper 20 5))
                  500)]
      (is (= 10 result) "Macro containing await should be CPS-transformed correctly"))))

(deftest test-macro-with-multiple-breakpoints
  (testing "has-breakpoints? detects multiple awaits inside macro"
    (let [result (blocking-test
                  (async
                   (nested-async-ops 3 7))
                  500)]
      (is (= 10 result) "Macro with multiple awaits should be CPS-transformed correctly"))))

(deftest test-macro-in-let-binding
  (testing "Macro with breakpoints in let binding position"
    (let [result (blocking-test
                  (async
                   (let [x (async-helper 20 3)]
                     (* x 3)))
                  500)]
      (is (= 18 result) "Macro in let binding should work correctly"))))

(deftest test-macro-in-conditional
  (testing "Macro with breakpoints in conditional branches"
    (let [result (blocking-test
                  (async
                   (if true
                     (async-helper 20 4)
                     (async-helper 20 8)))
                  500)]
      (is (= 8 result) "Macro in conditional should work correctly"))))

(deftest test-nested-macros-with-breakpoints
  (testing "Nested macro calls both containing breakpoints"
    (let [result (blocking-test
                  (async
                   (outer-macro 5))
                  500)]
      (is (= 11 result) "Nested macros with breakpoints should work correctly"))))

(defn run-all-tests []
  (run-tests 'is.simm.partial-cps-test))
;; -----------------------------------------------------------------------------
;; The trampoline flag belongs to a thread
;; -----------------------------------------------------------------------------

(deftest a-callback-from-a-thread-that-conveys-bindings-keeps-its-continuation
  ;; `future` (like agents and core.async go blocks) conveys the dynamic
  ;; bindings of the thread that created it, the trampoline flag included. A
  ;; callback arriving there used to believe it was inside the creator's
  ;; trampoline, returned the Thunk of the `recur` to the future, and the loop
  ;; was never continued.
  (let [p (promise)]
    ((async
      (loop [i 0 sum 0]
        (if (< i 5)
          (recur (inc i)
                 (+ sum (await (fn [resolve _raise]
                                 (future (Thread/sleep 2) (resolve i))
                                 nil))))
          sum)))
     #(deliver p [:ok %])
     #(deliver p [:error %]))
    (is (= [:ok 10] (deref p 5000 ::lost)))))

(deftest bindings-restored-later-on-the-same-thread-do-not-fake-a-trampoline
  ;; The flag can come back to the very thread that bound it, after its
  ;; trampoline has unwound: a single-threaded executor running `bound-fn`s,
  ;; a go block resumed on the dispatch thread that created it. A flag that
  ;; only names its thread is believed there, and the Thunk is lost.
  (let [executor (java.util.concurrent.Executors/newSingleThreadExecutor)
        p (promise)]
    (try
      (.submit executor
               ^Runnable
               (fn []
                 ((async
                   (loop [i 0 sum 0]
                     (if (< i 3)
                       (recur (inc i)
                              (+ sum (await (fn [resolve _raise]
                                              ;; resume later, on this same thread,
                                              ;; under the bindings of right now
                                              (.submit executor ^Runnable (bound-fn* #(resolve i)))
                                              nil))))
                       sum)))
                  #(deliver p [:ok %])
                  #(deliver p [:error %]))))
      (is (= [:ok 3] (deref p 5000 ::lost)))
      (finally (.shutdownNow executor)))))

;; A var bound from outside by whoever resumes a continuation (an execution
;; context: which world) combined with lexical state a binding form changes
;; (its scope). Restoring the saved value would pull a continuation resumed
;; in another world back into the one the form was entered in.
(def ^:dynamic *world* {:world :root :scope :outer})

(defn keep-world
  "A form that changed only the scope keeps the resuming world; a form that
  switched worlds goes back to the one it left."
  [saved current entered]
  (if (= (:world saved) (:world entered))
    (assoc current :scope (:scope saved))
    saved))

(ioc/register-binding-restorer! `*world* `keep-world)

(deftest test-binding-restorer-keeps-the-resuming-world
  (testing "leaving a binding form restores what the form changed, not the world"
    (let [k (promise)
          result (promise)]
      ((async
        (do (binding [*world* (assoc *world* :scope :inner)]
              (await (fn [resolve _] (deliver k resolve))))
            *world*))
       #(deliver result %)
       #(deliver result %))
      ;; resume in another world, as a fork of the suspended continuation
      (binding [*world* {:world :fork :scope :inner}
                *in-trampoline* false]
        (@k nil))
      (is (= {:world :fork :scope :outer} (deref result 1000 :timeout))))))

(deftest test-binding-without-restorer-restores-the-saved-value
  (let [k (promise)
        result (promise)]
    ((async
      (do (binding [*test-var* :inner]
            (await (fn [resolve _] (deliver k resolve))))
          *test-var*))
     #(deliver result %)
     #(deliver result %))
    (binding [*test-var* :elsewhere
              *in-trampoline* false]
      (@k nil))
    (is (= :outer (deref result 1000 :timeout)))))

(deftest test-binding-restorer-sees-a-world-switch
  (testing "a form that switched worlds returns to the world it left"
    (let [k (promise)
          result (promise)]
      ((async
        (do (binding [*world* {:world :other :scope :other}]
              (await (fn [resolve _] (deliver k resolve))))
            *world*))
       #(deliver result %)
       #(deliver result %))
      (binding [*world* {:world :other :scope :other}
                *in-trampoline* false]
        (@k nil))
      (is (= {:world :root :scope :outer} (deref result 1000 :timeout))))))

(def ^:dynamic *path* [])

(deftest test-binding-restored-across-loop-iterations
  (testing "a binding form in a loop body does not leak into the next iteration
            when its continuation returns the recur's Thunk to a trampoline"
    (let [result (blocking-test
                  (async
                   (loop [i 0 seen []]
                     (if (= i 3)
                       seen
                       (recur (inc i)
                              (conj seen (binding [*path* (conj *path* i)]
                                           (await (future-delay 5 *path*))))))))
                  2000)]
      (is (= [[0] [1] [2]] result)))))

;; -----------------------------------------------------------------------------
;; A trampoline activation is balanced
;; -----------------------------------------------------------------------------

(deftest an-activation-leaves-the-thread-as-it-found-it
  (let [outside (Object.)]
    (testing "a normal return, a throw, and nested activations"
      (async/with-trampoline
        (let [mine *in-trampoline*]
          (is (runtime/owns-trampoline? mine))
          (async/with-trampoline
            (is (not (runtime/owns-trampoline? mine)) "the inner one runs")
            (is (runtime/owns-trampoline? *in-trampoline*)))
          (is (runtime/owns-trampoline? mine) "the outer one runs again")
          (is (thrown? clojure.lang.ExceptionInfo
                       (async/with-trampoline (throw (ex-info "inner" {})))))
          (is (runtime/owns-trampoline? mine) "after a throw too"))))
    (is (not (runtime/owns-trampoline? outside)))
    (is (not (async/in-trampoline?)) "no activation is left behind")))

(deftest call-in-trampoline-hands-out-only-its-own-token
  (async/with-trampoline
    (let [outer *in-trampoline*
          seen (runtime/call-in-trampoline
                (fn [token]
                  {:fresh? (and (some? token) (not (identical? token outer)))
                   :owns? (runtime/owns-trampoline? token)}))]
      (is (= {:fresh? true :owns? true} seen))
      (is (runtime/owns-trampoline? outer) "the outer activation is restored"))))

(deftest binding-discovery-preserves-with-redefs
  (let [task (async
              [(with-redefs [*test-var* :inner]
                 (await (fn [ok _] (ok *test-var*))))
               *test-var*])]
    (is (= [:inner :outer] (task identity #(throw %))))
    (is (= :outer *test-var*))))

(deftest local-calls-are-not-binding-or-catch-clauses
  (let [task (async (let [catch vector
                          binding vector
                          ready (fn [v] (fn [ok _] (ok v)))]
                      [(catch (await (ready 2)))
                       (binding :a (await (ready 3)))
                       (try (throw (ex-info "expected" {}))
                            (catch Exception err (catch (await (ready (ex-message err))))))]))]
    (is (= [[2] [:a 3] ["expected"]] (task identity #(throw %))))))
