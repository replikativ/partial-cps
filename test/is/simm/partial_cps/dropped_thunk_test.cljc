(ns is.simm.partial-cps.dropped-thunk-test
  "Work started inside a running trampoline by code that drops what the
   entry point returned still runs, exactly once.

   Inside a trampoline an `async` expression returns its next bounce as a
   Thunk for its caller to return to the trampoline. `await` does. A callback
   that starts more asynchronous work and returns nil does not, nor does a
   test runner calling the next test from `done`. Before, that work stopped
   at its first bounce, silently."
  (:refer-clojure :exclude [await])
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [cljs.test :refer-macros [deftest is testing]])
            #?(:clj [is.simm.partial-cps.async :as pcps :refer [async await with-trampoline]]
               :cljs [is.simm.partial-cps.async :as pcps :refer [await]])
            [is.simm.partial-cps.runtime :as runtime])
  #?(:cljs (:require-macros [is.simm.partial-cps.async :refer [async with-trampoline]])))

(defn- bouncing
  "An async expression that bounces through the trampoline: a loop that
   awaits on every iteration. Resolves `n`."
  [n]
  (async (loop [i 0]
           (if (< i n)
             (recur (+ i (await (async 1))))
             i))))

(defn- outer
  "An async expression that resolves after an await, so that its callback
   runs inside the trampoline that drives it."
  []
  (async (await (async :outer))))

(deftest work-started-in-a-callback-runs-when-the-callback-drops-it
  (let [out (atom [])]
    ((outer)
     (fn [_]
       ((bouncing 5) #(swap! out conj [:ok %]) #(swap! out conj [:error %]))
       nil)
     #(swap! out conj [:outer-error %]))
    (is (= [[:ok 5]] @out)
        "completes before the outermost call returns")))

(deftest work-started-in-a-callback-runs-when-the-callback-returns-it
  (let [out (atom [])]
    ((outer)
     (fn [_] ((bouncing 5) #(swap! out conj [:ok %]) #(swap! out conj [:error %])))
     #(swap! out conj [:outer-error %]))
    (is (= [[:ok 5]] @out))))

(deftest offered-work-runs-exactly-once
  (testing "whether the caller returns the Thunk or drops it"
    (doseq [return? [true false]]
      (let [steps (atom 0) done (atom [])]
        ((outer)
         (fn [_]
           (let [r ((async (loop [i 0]
                             (swap! steps inc)
                             (if (< i 3)
                               (recur (+ i (await (async 1))))
                               i)))
                    #(swap! done conj %)
                    #(swap! done conj [:error %]))]
             (when return? r)))
         #(swap! done conj [:outer-error %]))
        (is (= 4 @steps) (str "each iteration once, return? " return?))
        (is (= [3] @done) (str "resolved once, return? " return?))))))

(deftest a-wrapper-forced-again-does-not-rerun-its-work
  (let [steps (atom 0)
        held (atom nil)]
    (with-trampoline
      (let [t (runtime/offer pcps/*in-trampoline*
                             (runtime/->thunk (fn [] (swap! steps inc) :done)))]
        (reset! held t)
        t))
    (is (= 1 @steps) "forced by the trampoline")
    (is (nil? (runtime/force-thunk @held)) "a second force is empty")
    (is (= 1 @steps))))

(deftest a-long-chain-of-dropped-starts-stays-flat
  ;; Each computation starts the next one from its callback and drops it.
  ;; The trampoline runs them one after another, not one inside another.
  (let [n 2000
        finished (atom 0)]
    (letfn [(start [k]
              ((bouncing 2)
               (fn [_]
                 (swap! finished inc)
                 (when (< k n) (start (inc k)))
                 nil)
               (fn [e] (throw e))))]
      ((outer) (fn [_] (start 1) nil) (fn [e] (throw e))))
    (is (= n @finished))))

(deftest a-trampoline-keeps-no-backlog-when-callers-return-their-thunks
  ;; A hot loop offers a Thunk on every iteration; each one is forced by the
  ;; trampoline right after. The activation clears those out in batches, so
  ;; what it holds stays bounded however long the loop runs.
  (let [sizes (atom [])]
    (with-trampoline
      ((async (loop [i 0]
                (when (< i 10000)
                  (await (async 1))
                  (when (zero? (mod i 100))
                    (swap! sizes conj (count (.-pending ^is.simm.partial_cps.runtime.Activation
                                              pcps/*in-trampoline*))))
                  (recur (inc i)))))
       identity
       (fn [e] (throw e))))
    (is (= 100 (count @sizes)))
    (is (every? #(< % 128) @sizes) (str "largest: " (apply max @sizes)))))

(deftest caught-rejections-resume-the-loop
  (doseq [mode [:returned :dropped :later]]
    (let [resume (atom nil)
          results (atom [])
          fail (fn [_ reject]
                 (let [deliver! #(reject (ex-info "retry" {}))]
                   (case mode
                     :returned (deliver!)
                     :dropped (do (deliver!) nil)
                     :later (do (reset! resume deliver!) nil))))
          op (async (loop [i 0]
                      (if (< i 3)
                        (recur (+ i (try (await fail)
                                         (catch #?(:clj Exception :cljs :default) _ 1))))
                        i)))]
      (op #(swap! results conj %) #(swap! results conj [:error %]))
      (when (= mode :later)
        (dotimes [_ 3]
          (let [f @resume]
            (reset! resume nil)
            (when f (f)))))
      (is (= [3] @results) (str mode)))))

(deftest draining-finishes-other-work-before-rethrowing
  (doseq [body-fails? [false true]]
    (let [seen (atom [])
          body-error (ex-info "body" {})
          drain-error (ex-info "drain" {})
          offer! (fn [f] (runtime/offer pcps/*in-trampoline* (runtime/->thunk f)))
          failure (try
                    (with-trampoline
                      (offer! (fn []
                                (offer! #(swap! seen conj :later))
                                (throw drain-error)))
                      (offer! #(swap! seen conj :next))
                      (when body-fails? (throw body-error)))
                    (catch #?(:clj Throwable :cljs :default) e e))]
      (is (identical? (if body-fails? body-error drain-error) failure))
      (is (= [:next :later] @seen)))))

(deftest each-invocation-owns-its-bounce
  (let [seen (atom [])
        resume (fn [x] (runtime/->thunk #(swap! seen conj x)))]
    (with-trampoline
      (pcps/invoke-continuation resume :dropped)
      (pcps/invoke-continuation resume :returned))
    (is (= [:returned :dropped] @seen))))

(deftest forwarding-rejection-stays-stack-safe
  (let [failure (ex-info "bottom" {})
        seen (atom [])]
    (letfn [(chain [n]
              (async
               ;; Bounce before descending so only the rejection path
               ;; could grow the host stack.
               (loop [i 0]
                 (if (zero? i)
                   (recur (await (async 1)))
                   (if (pos? n)
                     (await (chain (dec n)))
                     (throw failure))))))]
      ((chain 2000) #(swap! seen conj %) #(swap! seen conj %))
      (is (= 1 (count @seen)))
      (is (identical? failure (first @seen))))))
