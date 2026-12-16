(ns is.simm.partial-cps.async
  (:refer-clojure :exclude [await])
  (:require [is.simm.partial-cps.runtime :as runtime]
            #?(:clj [is.simm.partial-cps.ioc :as ioc :refer [has-breakpoints? invert]]))
  #?(:cljs (:require-macros [is.simm.partial-cps.async :refer [async async+sync with-trampoline]])))

(defn await
  "Awaits the asynchronous execution of continuation-passing style function
   async-cb, applying it to args and two extra callback functions: resolve and
   raise. cps-fn is expected to eventually either call resolve with the result,
   call raise with the exception or just throw in the calling thread. A
   cps-fn that calls resolve or raise SYNCHRONOUSLY, on the calling thread,
   should return what that call returned: inside a loop it is the Thunk of the
   `recur`, and returning it lets the trampoline that called cps-fn force it in
   place. A cps-fn that returns something else loses nothing: the trampoline
   runs that Thunk before it exits instead. The return value of a cps-fn that
   completes later is ignored. Effectively returns the value passed to
   resolve or throws the exception passed to raise (or thrown) but does not
   block the calling tread.

   Must be called in an asynchronous function. Note that any nested functions
   defined with fn, letfn, reify or deftype are considered outside of
   asynchronous scope."
  [async-cb]
  (throw (ex-info "await called outside of asynchronous scope" {:async-cb async-cb})))

(def ^:dynamic *in-trampoline*
  "The token of the trampoline activation the current continuation runs in, or
   false. Read it through `in-trampoline?`, start a trampoline with
   `with-trampoline`. Binding it to false forces a fresh trampoline."
  false)

(defn in-trampoline?
  "True when a trampoline is running on this thread that will force the Thunk
   the current continuation returns. See `runtime/owns-trampoline?` for why the
   flag alone does not say so."
  []
  (runtime/owns-trampoline? *in-trampoline*))

#?(:clj
   (defmacro with-trampoline
     "Evaluate `body` as a new trampoline activation and force the Thunks it
      returns. For code that starts trampolines of its own; `async` and
      `invoke-continuation` already do."
     [& body]
     `(runtime/call-in-trampoline
       (fn [token#]
         (binding [*in-trampoline* token#]
           (try
             ;; The initial segment creates its closures outside the loop.
             ;; CLJS emits per-iteration closure wrappers inside loop bindings.
             (let [initial# (do ~@body)]
               (loop [result# initial#]
                 (if (runtime/thunk? result#)
                   (recur (runtime/force-thunk result#))
                   result#)))
             ;; On a failing body, drain with the original failure first.
             ;; The finally then finds an empty queue.
             (catch ~(if (:js-globals &env) :default `Throwable) t#
               (runtime/drain! token# [t#]))
             (finally (runtime/drain! token#))))))))

(defn invoke-continuation
  "Invoke a CPS continuation, handling Thunk returns via trampoline.

  This is the universal continuation invocation wrapper that ensures
  Thunks are properly trampolined, preventing stack overflow in loops.

  Usage:
    (invoke-continuation resolve-fn value)
    (invoke-continuation reject-fn error)

  If the continuation returns a Thunk, it will be executed via trampoline.
  This is essential for loop/recur constructs in CPS-transformed code."
  [cont-fn & args]
  (let [result (apply cont-fn args)]
    (if (runtime/thunk? result)
      (let [token *in-trampoline*]
        (if (runtime/owns-trampoline? token)
          ;; Already in a trampoline: offer it, so that a caller that drops it
          ;; does not lose it.
          (runtime/offer token result)
          ;; Not in trampoline, execute it
          (with-trampoline result)))
      result)))

(defn- wrap-rejection [reject]
  (fn [err] (invoke-continuation reject err)))

;; Forwarding an unchanged handler down a long chain must not build a
;; matching chain of calls on rejection. Keep it a native callback on JS.
(defn ^:no-doc rejection-handler [reject]
  #?(:clj (if (::rejection-handler (meta reject))
            reject
            (with-meta (wrap-rejection reject) {::rejection-handler true}))
     :cljs (if (and (fn? reject) (true? (.-partial_cps_reject ^js reject)))
             reject
             (let [f (wrap-rejection reject)]
               (set! (.-partial_cps_reject ^js f) true)
               f))))

(defn ^:is.simm.partial-cps.ioc/eager-arguments await-handler
  "Provides effect handler code for await.

  :is.simm.partial-cps.ioc/eager-arguments opts this function-style handler
  into argument evaluation before registered scope data is captured.

  Receives ctx map containing:
  - :env - macro expansion environment (&env)
  - :r - success continuation
  - :e - error continuation
  - :breakpoints - registered breakpoints
  Plus any additional macro-specific context fields."
  [ctx r e]
  (fn [args]
    (assert (= (count args) 1) (str "Expected 1 argument, got " args))
    (let [env (:env ctx)]
      ;; `safe-r#` is a single-reference, non-self-recursive resume callback, emitted
      ;; once PER await. Bind it as a `let`-scoped ANONYMOUS fn rather than `letfn`:
      ;; cljs's analyzer runs a second analysis pass over *named* fns, which compounds
      ;; multiplicatively across the per-await nesting (O(2^N) compile). Anonymous fns
      ;; skip that pass → linear compile. (Semantically identical here.)
      ;; A caught rejection can recur just like a successful resume.
      ;; Drive its return value too, without catching errors from the
      ;; rejection handler and feeding them back to the same handler.
      `(let [safe-e# (rejection-handler ~e)
             safe-r# (fn [v#]
                       (try
                         ;; One read of the dynamic var: it is on every resume.
                         (let [token# *in-trampoline*]
                           (if (runtime/owns-trampoline? token#)
                             (runtime/offer token# (~r v#))
                             (with-trampoline (~r v#))))
                         (catch ~(if (:js-globals env) :default `Throwable) t# (safe-e# t#))))]
         (~(first args) safe-r# safe-e#)))))

(def ^:no-doc breakpoints
  {`await `await-handler
   ;; ClojureScript >= 1.12 added a core `await` MACRO (native JS async/await interop).
   ;; It is auto-referred into every ns and, being a macro, wins over a `:refer`'d
   ;; partial-cps `await` in call position. We register it as the SAME CPS breakpoint so
   ;; that inside a partial-cps `async`, a bare `(await x)` is CPS-transformed whether it
   ;; resolves to partial-cps's `await` or `cljs.core/await` — no per-ns
   ;; `(:refer-clojure :exclude [await])` needed. (On the JVM `cljs.core/await` never
   ;; resolves, so this key is simply inert there.)
   'cljs.core/await `await-handler})

(defn async-expr?
  "Is x an asynchronous expression produced by the `async` macro (or `all`)?
   Async expressions ARE plain 2-arity fns (fn? returns true — duck-typed
   consumers keep working); this predicate is the reliable discriminator for
   contracts where a fn-as-VALUE must be distinguished from an async return
   (e.g. a query engine awaiting user functions that may themselves be
   async). cljs: a property stamped on the emitted fn at creation.
   clj: metadata (async exprs are rarely hot on the JVM)."
  [x]
  #?(:clj  (boolean (and (fn? x) (:is.simm.partial-cps/async (meta x))))
     :cljs (boolean (and (fn? x) (true? (.-partial_cps_async_expr ^js x))))))

#?(:clj
   (defmacro ^{:partial-cps/scope true} async
     "Defines a function that takes a successful and exceptional continuation,
   and runs the body, suspending execution whenever any of the breakpoints (await) is
   encountered, and eventually calling one of the continuations with the
   result.

   A call of the form (breakpoint args..) is forwarded to the corresponding handler
   (handler succ exc args..), which is expected to eventually call either succ
   with the value or exc with exception to substitute the original call result
   and resuming the execution."
     [& body]
     (let [r (gensym) e (gensym)
           params {:r r :e e :env &env :breakpoints breakpoints}
           form (cons 'do body)
           fn-form `(fn [~r ~e]
                      (try
                        (let [token# *in-trampoline*
                              ~e (rejection-handler ~e)]
                          (if (runtime/owns-trampoline? token#)
                            (runtime/offer token# ~(invert params form))
                            (with-trampoline ~(invert params form))))
                        (catch ~(if (:js-globals &env) :default `Throwable) t# (invoke-continuation ~e t#))))]
       (if (:js-globals &env)
         `(let [f# ~fn-form]
            (set! (.-partial_cps_async_expr f#) true)
            f#)
         `(with-meta ~fn-form {:is.simm.partial-cps/async true})))))

#?(:clj
   (defmacro ^{:partial-cps/scope true} async+sync
     "One body, two execution modes — the dual-mode foundation.

   Emits `(if sync? <direct-sync-form> (async body…))` on BOTH platforms —
   a runtime dispatch amortized at whatever frequency the enclosing
   function is called. `sync?` is honored everywhere: the CPS arm (with
   its multi-shot, copyable continuations) is as available on the JVM as
   on cljs.

   When `sync?` is the LITERAL true or false the untaken arm is pruned at
   compile time — zero overhead and no dead code. Consumers with a
   platform-static mode (e.g. an engine that is always synchronous on the
   JVM) should express that policy in a wrapper macro passing the literal,
   not rely on the platform to imply it.

   The strip resolves symbols with the SAME resolution the async transform
   uses (an aliased or fully-qualified await strips; a breakpoint that is
   also a macro, e.g. cljs.core/await, is matched before expansion), so no
   suspension point can survive into the sync arm and throw at runtime.
   The walk is env-threaded through binding forms, fn literals are opaque
   in BOTH arms (a bare await inside one is a compile-time error — wrap the
   fn body in its own (async …) if it should produce an async expression)."
     [sync? & body]
     (let [form (cons 'do body)
           ctx {:breakpoints breakpoints :env &env}]
       (cond
         (true? sync?) (ioc/strip-breakpoints form ctx)
         (false? sync?) `(async ~@body)
         :else `(if ~sync?
                  ~(ioc/strip-breakpoints form ctx)
                  (async ~@body))))))

(defn all
  "Async expression resolving to a vector of the results of `exprs` — each
   an async expression — invoked IN ORDER, each driven to its first true
   suspension (or completion) before the next launches. All-warm inputs
   therefore complete synchronously and the whole `all` resolves before it
   returns, preserving the trampoline's sync-completion property. Rejects
   with the FIRST error; other branches keep running to completion (no
   cancellation — partial-cps has no cancellation primitive). Each expr is
   invoked exactly once. Only its first completion counts. Empty input resolves to []."
  [exprs]
  (let [exprs (vec exprs)
        n (count exprs)
        f (fn [resolve reject]
            (if (zero? n)
              (invoke-continuation resolve [])
              (let [results #?(:clj (object-array n) :cljs (make-array n))
                    remaining (atom n)
                    rejected? (atom false)]
                (loop [i 0]
                  (when (< i n)
                    (let [settled? (atom false)
                          succeed (fn [v]
                                    (when (compare-and-set! settled? false true)
                                      (aset results i v)
                                      (when (and (zero? (swap! remaining dec))
                                                 (not @rejected?))
                                        (invoke-continuation resolve (vec results)))))
                          fail (fn [err]
                                 (when (and (compare-and-set! settled? false true)
                                            (compare-and-set! rejected? false true))
                                   (invoke-continuation reject err)))]
                      ;; Drive each branch to suspension before starting the next.
                      (try
                        (with-trampoline ((nth exprs i) succeed fail))
                        (catch #?(:clj Throwable :cljs :default) err
                          ;; Do not reinterpret errors from downstream continuations.
                          (if @settled? (throw err) (with-trampoline (fail err))))))
                    (recur (inc i))))
                nil)))]
    #?(:cljs (set! (.-partial_cps_async_expr f) true))
    #?(:clj (with-meta f {:is.simm.partial-cps/async true})
       :cljs f)))
