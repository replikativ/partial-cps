(ns is.simm.partial-cps.runtime
  (:refer-clojure :exclude [bound-fn]))

(defn ^:no-doc bound-fn
  [f]
  #?(:clj
     ;; Delegate to clojure.core/bound-fn* (identical frame-capture
     ;; semantics on the JVM; note bound-fn without the * is a macro taking
     ;; an fntail, not a fn value) instead of hand-rolling
     ;; Var/getThreadBindingFrame statics, which alternative runtimes
     ;; (e.g. Jolt) do not expose.
     (clojure.core/bound-fn* f)
     ;; no dynamic binding support for async code in cljs (same for core.async)
     :cljs identity))

(def ^:dynamic ^:no-doc *scope-frame*
  "Embedder-provided lexical scope descriptors; never a thread binding frame."
  nil)

(defn- capture-scope [frame]
  (mapv (fn [[_ [capture restore bind-value]]]
          [restore bind-value (capture)]) frame))

(defn- call-in-scope [frame captured f]
  ;; Resolve every value in the runner's context before pushing bindings.
  (let [values (mapv (fn [[restore bind-value value]] [bind-value (restore value)]) captured)]
    (binding [*scope-frame* frame]
      (letfn [(run [i]
                (if (< i (count values))
                  (let [[bind-value value] (nth values i)]
                    (bind-value value #(run (inc i))))
                  (f)))]
        (run 0)))))

(defn ^:no-doc scope-continuation
  "Capture registered embedder scope data for a continuation. The runner
  supplies execution authority; adapters restore only their lexical scope."
  [k]
  (if (seq *scope-frame*)
    (let [frame *scope-frame* captured (capture-scope frame)]
      (fn [value] (call-in-scope frame captured #(k value))))
    k))

(defn- scope-thunk [f]
  (if (seq *scope-frame*)
    (let [frame *scope-frame* captured (capture-scope frame)]
      (fn [] (call-in-scope frame captured f)))
    f))

(deftype Thunk [f])

(defn ->thunk
  "Create a thunk for trampolining"
  [f]
  (Thunk. (scope-thunk f)))

(defn thunk?
  "Whether `x` is a trampoline Thunk.

   Emitted CPS code (the `async` macro + await-handler) MUST call this fn rather
   than inline `(instance? Thunk x)`: a fn is referenced by an ns-qualified VAR
   (`is.simm.partial-cps.runtime/thunk?`), which resolves under any macro
   re-scoping. The dotted TYPE symbol `is.simm.partial_cps.runtime.Thunk` is a
   property-access form on cljs that some macros (e.g. `cljs.test/async`)
   re-scope to `cljs.test.is.simm…` → `undefined` at runtime. spindel hit exactly
   this and worked around it locally (seq/core.cljc); centralizing it here lets
   that workaround go away."
  [x]
  (instance? Thunk x))

(defn force-thunk
  "Run a Thunk's deferred fn — one trampoline bounce. Companion to `thunk?`;
   keeps the `Thunk` type reference inside this namespace (see `thunk?`)."
  [t]
  ((.-f ^Thunk t)))

;; -----------------------------------------------------------------------------
;; Which trampoline is running here?
;;
;; Host-specific, so it lives here: `async.cljc` is also interpreted inside
;; sandboxes (SCI with interop locked) that inject this namespace natively.
;;
;; `async/*in-trampoline*` alone cannot answer the question. It is a dynamic
;; var, and dynamic bindings travel: `future`, agents, `bound-fn` and
;; core.async go blocks restore the bindings of whoever created them, on
;; another thread or LATER ON THE SAME ONE, when the trampoline that bound the
;; flag has long unwound. A continuation that believes such a flag returns its
;; Thunk to a caller that is no trampoline, and is lost. So every activation
;; has its own token; the var carries it (and travels), this thread-local
;; carries it too (and does not), and a trampoline is running here exactly
;; when the two agree.
;; -----------------------------------------------------------------------------

(def ^:private active-trampoline
  #?(:clj (ThreadLocal.) :cljs (volatile! nil)))

;; -----------------------------------------------------------------------------
;; Thunks handed to a trampoline by code that may drop them
;;
;; Inside a running trampoline, an entry point (an `async` expression being
;; invoked, an `await` resuming, `invoke-continuation`) returns its next bounce
;; as a Thunk instead of running it, so that deep chains do not grow the stack.
;; Its CALLER is meant to return that Thunk to the trampoline. `await` does.
;; Ordinary code need not: a callback that starts more asynchronous work and
;; returns nil, a test runner, an event handler. The Thunk was then lost, and
;; the work with it, silently.
;;
;; So an entry point OFFERS the Thunk: it registers it with the running
;; activation and returns a run-once wrapper of it. A caller that returns the
;; wrapper keeps the work exactly where it was. A caller that drops it leaves
;; it registered, and the activation runs it before it exits. Either way it
;; runs once: the wrapper hands its Thunk out a single time, whoever forces
;; it, through `force-thunk` or not.
;; -----------------------------------------------------------------------------

(deftype ^:no-doc Activation [pending])

(defn- new-activation []
  (Activation. #?(:clj (java.util.ArrayList.) :cljs (array))))

(defprotocol ^:no-doc IOffered
  (-taken? [this] "Whether the offered Thunk was handed out."))

;; The Thunk's own fn: forcing it runs the offered Thunk once, and is empty after.
(deftype ^:no-doc Offered [#?(:clj ^:volatile-mutable thunk :cljs ^:mutable thunk)]
  IOffered
  (-taken? [_] (nil? thunk))
  #?@(:clj [clojure.lang.IFn
            (invoke [_]
                    (let [t thunk]
                      (when (some? t)
                        (set! thunk nil)
                        (force-thunk t))))]
      :cljs [IFn
             (-invoke [_]
                      (let [t thunk]
                        (when (some? t)
                          (set! thunk nil)
                          (force-thunk t))))]))

(defn- offered? [t]
  (instance? Offered (.-f ^Thunk t)))

(defn- pending-count [pending]
  #?(:clj (.size ^java.util.ArrayList pending) :cljs (.-length pending)))

(defn- compact!
  "Remove the entries of `pending` whose Thunk was already taken, keeping the
   order of the rest."
  [pending]
  #?(:clj (.removeIf ^java.util.ArrayList pending
                     (reify java.util.function.Predicate
                       (test [_ offered] (-taken? offered))))
     :cljs (let [n (.-length pending)]
             (loop [i 0 kept 0]
               (if (< i n)
                 (let [offered (aget pending i)]
                   (if (-taken? offered)
                     (recur (inc i) kept)
                     (do (aset pending kept offered)
                         (recur (inc i) (inc kept)))))
                 (set! (.-length pending) kept))))))

(defn offer
  "Return `result` from an entry point running in the trampoline activation
   `token` (the owned value of `async/*in-trampoline*`). A Thunk is registered
   with the activation and returned wrapped, so that it runs once whether the
   caller returns it to the trampoline or drops it. Anything else is returned
   as it is."
  [token result]
  (if (and (thunk? result) (not (offered? result)))
    (let [pending (.-pending ^Activation token)
          n (pending-count pending)
          offered (Offered. result)]
      ;; A Thunk its caller returned is taken right after it is offered.
      ;; Clear those out at every power of two from 64 on: amortised O(1),
      ;; and `pending` stays within twice the number of dropped Thunks.
      (when (and (>= n 64) (zero? (bit-and n (dec n))))
        (compact! pending))
      #?(:clj (.add ^java.util.ArrayList pending offered)
         :cljs (.push pending offered))
      (Thunk. offered))
    result))

(defn drain!
  "Finish dropped work in offer order, including work offered while
   draining. Rethrow the first failure after all batches have run."
  ([token] (drain! token nil))
  ([token failure]
   ;; Box failures because JS can throw nil or false.
   (let [pending (.-pending ^Activation token)]
     (loop [failure failure]
       (if (zero? (pending-count pending))
         (when failure (throw (first failure)))
         (let [batch #?(:clj (let [^objects a (.toArray ^java.util.ArrayList pending)]
                               (.clear ^java.util.ArrayList pending)
                               a)
                        :cljs (.splice pending 0))]
           (recur
            (loop [i 0 failure failure]
              (if (= i (alength batch))
                failure
                (let [failure (try
                                (loop [r ((aget batch i))]
                                  (when (thunk? r)
                                    (recur (force-thunk r))))
                                failure
                                (catch #?(:clj Throwable :cljs :default) t
                                  (or failure [t])))]
                  (recur (inc i) failure)))))))))))

(defn enter-trampoline!
  "Mark a new trampoline activation on this thread. Returns [token previous]:
   bind `async/*in-trampoline*` to `token`, pass `previous` to
   `leave-trampoline!` in a `finally`."
  []
  (let [token (new-activation)
        previous #?(:clj (.get ^ThreadLocal active-trampoline) :cljs @active-trampoline)]
    #?(:clj (.set ^ThreadLocal active-trampoline token)
       :cljs (vreset! active-trampoline token))
    [token previous]))

(defn leave-trampoline!
  [previous]
  #?(:clj (if (nil? previous)
            (.remove ^ThreadLocal active-trampoline)
            (.set ^ThreadLocal active-trampoline previous))
     :cljs (vreset! active-trampoline previous))
  nil)

(defn owns-trampoline?
  "Whether `token`, the current value of `async/*in-trampoline*`, is the
   trampoline activation that is running on this thread right now."
  [token]
  (and (some? token)
       (identical? token #?(:clj (.get ^ThreadLocal active-trampoline)
                            :cljs @active-trampoline))))

(defn call-in-trampoline
  "Run `(f token)` as a new trampoline activation on this thread: `token` is
   the activation's, for `f` to bind as `async/*in-trampoline*` while it
   forces Thunks. The activation is left however `f` ends.

   An interpreter running untrusted code can expose this instead of
   `enter-trampoline!` and `leave-trampoline!`: the code then cannot leave an
   activation unbalanced, nor learn the token of another, and so cannot make a
   continuation that carries a stale one return its Thunk to no trampoline."
  [f]
  (let [[token previous] (enter-trampoline!)]
    (try
      (f token)
      (finally (leave-trampoline! previous)))))
