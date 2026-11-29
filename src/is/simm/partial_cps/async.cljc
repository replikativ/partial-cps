(ns is.simm.partial-cps.async
  (:refer-clojure :exclude [await])
  (:require [is.simm.partial-cps.runtime :as runtime]
            #?(:clj [is.simm.partial-cps.ioc :refer [has-breakpoints? invert]]))
  #?(:cljs (:require-macros [is.simm.partial-cps.async :refer [async with-trampoline]])))

(defn await
  "Awaits the asynchronous execution of continuation-passing style function
   async-cb, applying it to args and two extra callback functions: resolve and
   raise. cps-fn is expected to eventually either call resolve with the result,
   call raise with the exception or just throw in the calling thread. A
   cps-fn that calls resolve or raise SYNCHRONOUSLY, on the calling thread,
   must return what that call returned: inside a loop it is the Thunk of the
   `recur`, and the trampoline that called cps-fn is the one to force it. The
   return value of a cps-fn that completes later is ignored. Effectively returns the value passed to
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
           ;; The initial segment creates its closures outside the loop.
           ;; CLJS emits per-iteration closure wrappers inside loop bindings.
           (let [initial# (do ~@body)]
             (loop [result# initial#]
               (if (runtime/thunk? result#)
                 (recur (runtime/force-thunk result#))
                 result#))))))))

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
      (if (in-trampoline?)
        result  ; Already in trampoline, return Thunk
        ;; Not in trampoline, execute it
        (with-trampoline result))
      result)))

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
      `(let [safe-r# (fn [v#]
                       (try
                         (if (in-trampoline?)
                           (~r v#)
                           (with-trampoline (~r v#)))
                         (catch ~(if (:js-globals env) :default `Throwable) t# (~e t#))))]
         (~(first args) safe-r# ~e)))))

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
           form (cons 'do body)]
       `(fn [~r ~e]
          (try
            (if (in-trampoline?)
              ~(invert params form)
              (with-trampoline ~(invert params form)))
            (catch ~(if (:js-globals &env) :default `Throwable) t# (~e t#)))))))
