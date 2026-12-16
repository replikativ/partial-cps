(ns is.simm.partial-cps.ioc
  "Inversion of control, i.e. transformation into continuation-passing style (CPS)."
  #_(:require [cljs.analyzer :refer [resolve-var resolve-macro-var]]))

(defn resolve-var-cljs [env sym]
  ;; in cljs compilation
  (require 'cljs.analyzer)
  ((resolve 'cljs.analyzer/resolve-var) env sym))

(defn resolve-macro-var-cljs [env sym]
  ;; Use the compiler's actual expander lookup. resolve-macro-var consults
  ;; analyzer namespace tables which can omit macro-only namespaces (notably
  ;; under Shadow); get-expander also respects local shadowing and exclusions.
  (require 'cljs.analyzer)
  (when-let [v ((resolve 'cljs.analyzer/get-expander) sym env)]
    (let [m (meta v)]
      (assoc m :name (symbol (str (:ns m)) (name (:name m)))))))

(defn var-name [env sym]
  (when (symbol? sym)
    ;; Don't qualify special forms or core symbols that shouldn't be qualified
    (when-not (special-symbol? sym)
      (if (:js-globals env)
        ;; Macro lookup wins in call position, just as in the cljs compiler.
        ;; resolve-var may guess a current-namespace var for a macro-only name.
        (or (:name (resolve-macro-var-cljs env sym))
            (:name (resolve-var-cljs env sym)))
        ;; In Clojure — use str instead of .getName for SCI namespace compatibility
        (when-let [v (resolve env sym)]
          (let [m (meta v)
                nm (:name m)
                nsp (:ns m)]
            (when (and nm nsp)
              (symbol (str nsp) (name nm)))))))))

(defn- expand-clj [v form env]
  (try
    [(apply v form env (rest form)) true]
    (catch Exception cause
      ;; A cast may also have failed inside unrelated macro code. Report the
      ;; expansion context, preserve the cause and never retry the macro.
      ;; SCI can load this namespace without exposing JVM exception classes.
      (let [cast-error (resolve 'java.lang.ClassCastException)
            locals (when (and cast-error (instance? cast-error cause))
                     (into #{} (keep (fn [[s b]] (when (and (symbol? s) (true? b)) s))) env))]
        (if (empty? locals)
          (throw cause)
          (throw (ex-info
                  (str "Cast failed expanding " (first form) " with CPS locals " locals
                       ". Their &env entries indicate presence only. "
                       "If the macro needs JVM binding descriptors, expand it in "
                       "a synchronous function defined outside CPS.")
                  (merge (select-keys (meta form) [:line :column])
                         {:type ::macro-cast :macro (first form) :locals locals :file *file*})
                  cause)))))))

(defn expand-macro
  "Expand a macro form if it's actually a macro. Returns [expanded changed?],
   or nil when the form is no macro call or the macro returned the form itself.

   A ClojureScript compiler macro returns its `&form` for a call it doesn't
   rewrite, which then compiles as a call of the function of the same name:
   ClojureScript's analyzer, like Clojure's macroexpand, stops expanding when
   the expansion is the form. Expanding it again recursed until the stack
   overflowed."
  [form env]
  (when (and (seq? form) (symbol? (first form)))
    (let [sym (first form)
          result (if (:js-globals env)
                   ;; ClojureScript
                   (let [macro-info (resolve-macro-var-cljs env sym)]
                     (when (:macro macro-info)
                       (let [expanded (apply (resolve (:name macro-info))
                                             form env (rest form))]
                         [expanded true])))
                   ;; Clojure — use meta check for SCI compatibility (SCI vars lack .isMacro field)
                   (when-let [resolved (resolve env sym)]
                     (when (:macro (meta resolved))
                       (expand-clj resolved form env))))]
      (when-not (identical? form (first result))
        result))))

(defn binding-symbols
  "Names bound by a symbol or a Clojure destructuring form."
  [binding]
  (set (take-nth 2 (destructure [binding nil]))))

(defn- parameter-symbols [params]
  ;; Parameters are individual bindings. Destructuring the entire vector
  ;; invents a temporary local even for a zero-argument function.
  (mapcat binding-symbols (remove #{'&} params)))

(defn bind-locals
  "Extend lexical scope for resolution and macro expansion. New JVM locals
   support membership tests only. The host has not analyzed their initializers
   and cannot supply Compiler$LocalBinding descriptors here."
  [env syms]
  (if (:js-globals env)
    (update env :locals (fnil into {}) (map (fn [s] [s {:name s}])) syms)
    (into (or env {}) (map (fn [s] [s true])) syms)))

(defn- own-scope? [ctx env sym]
  (when (symbol? sym)
    (let [resolved (var-name env sym)
          macro-info (when (:js-globals env) (resolve-macro-var-cljs env sym))
          v (if (:js-globals env)
              (when (:name macro-info) (resolve (:name macro-info)))
              (resolve env sym))]
      (or (contains? (:opaque-scopes ctx) resolved)
          (:partial-cps/scope (meta v))))))

(defn- local-name? [env sym]
  (contains? (if (:js-globals env) (:locals env) env) sym))

(defn- catch-clause? [form]
  (and (seq? form) (= 'catch (first form))))

(defn- binding-operator? [env head]
  (when (and (symbol? head) (not (local-name? env head)))
    (let [n (namespace head)]
      (case (name head)
        "binding" (contains? #{nil "clojure.core" "cljs.core"} n)
        "with-redefs" (contains? #{nil "cljs.core"} n)
        false))))

(defn- case-expressions [env form]
  ;; Skip dispatch literals and the JVM hash table's keys.
  (if (:js-globals env)
    (let [[_ expr _keys values default] form]
      (list* expr default values))
    (let [[_ expr _shift _mask default table] form]
      (list* expr default (map second (vals table))))))

(defn- member-expressions [[_ target member & args]]
  (cons target (if (seq? member) (rest member) args)))

(defn assert-no-bare-breakpoints!
  "Reject suspension in an opaque closure, including macro-hidden sites.
  Macros marked :partial-cps/scope (or named in ctx :opaque-scopes) establish
  their own transform and are not inspected. Local binding and destructuring
  scope is respected; quotes and method names are never treated as calls."
  [{:keys [breakpoints env] :as ctx} outer]
  (letfn [(fail! [f]
            (let [site (merge (meta outer) (meta f))]
              (throw (ex-info
                      (str "Cannot suspend at `" (first f)
                           "` inside an opaque closure. Use a loop, an explicit "
                           "asynchronous sequence, or a nested async/spin scope "
                           "consumed by a CPS-aware caller.")
                      {:type ::unsupported-suspension
                       :breakpoint (var-name env (first f))
                       :form outer :site f :file *file*
                       :line (:line site) :column (:column site)}))))
          (scan-bindings [env bindings body]
            (loop [env env ps (seq (partition 2 bindings))]
              (if-let [[[b value] & more] ps]
                (do (scan env value)
                    (recur (bind-locals env (binding-symbols b)) more))
                (doseq [f body] (scan env f)))))
          (scan-fn [env f]
            (let [tail (rest f)
                  self (when (symbol? (first tail)) (first tail))
                  tail (if self (rest tail) tail)
                  env (if self (bind-locals env [self]) env)
                  arities (if (vector? (first tail)) [tail] tail)]
              (doseq [[params & body] arities]
                (let [env' (bind-locals env (parameter-symbols params))]
                  (doseq [x body] (scan env' x))))))
          (scan [env f]
            (cond
              (seq? f)
              (let [head (first f)]
                (cond
                  (#{'quote 'var} head) nil
                  (own-scope? ctx env head) nil
                  (and (symbol? head) (contains? breakpoints (var-name env head))) (fail! f)
                  :else
                  (if-let [[expanded _] (expand-macro f env)]
                    (scan env expanded)
                    (case head
                      (fn fn*) (scan-fn env f)
                      (let* loop*) (scan-bindings env (second f) (nnext f))
                      letfn* (let [env' (bind-locals env (take-nth 2 (second f)))]
                               (doseq [x (concat (take-nth 2 (rest (second f))) (nnext f))]
                                 (scan env' x)))
                      try (doseq [clause (rest f)]
                            (if (catch-clause? clause)
                              (let [[_ _cls local & body] clause
                                    env' (bind-locals env [local])]
                                (doseq [x body] (scan env' x)))
                              (scan env clause)))
                      case* (doseq [x (case-expressions env f)] (scan env x))
                      (reify* deftype*)
                      (let [fields (if (= head 'deftype*) (nth f 3) [])
                            env' (bind-locals env fields)]
                        (doseq [[_ params & body] (filter seq? (rest f))]
                          (when (vector? params)
                            (let [env'' (bind-locals env' (parameter-symbols params))]
                              (doseq [x body] (scan env'' x))))))
                      . (doseq [x (member-expressions f)] (scan env x))
                      (doseq [x f] (scan env x))))))
              (map? f) (doseq [[k v] f] (scan env k) (scan env v))
              (coll? f) (doseq [x f] (scan env x))))]
    (scan env outer)))

;; Structural equality ignores metadata visible to &form. A shared form
;; can also be expanded under different &env bindings during inversion.
(defmacro ^:private occurrence-hash [form]
  ;; Locked SCI contexts need not expose System. Source coordinates make
  ;; cheap buckets there. Never structurally hash a form: even quoted data
  ;; could be lazy. Collisions are resolved by identity on both platforms.
  (if (resolve 'java.lang.System)
    `(System/identityHashCode ~form)
    `(let [m# (meta ~form)]
       (hash [(:line m#) (:column m#)]))))

(deftype ^:private Occurrence [form env]
  Object
  (hashCode [_] (occurrence-hash form))
  (equals [_ other]
    (and (instance? Occurrence other)
         (identical? form (.-form ^Occurrence other))
         (identical? env (.-env ^Occurrence other)))))

(defn- expansion [form env cache]
  (when (seq? form)
    (let [key (when cache (Occurrence. form env))]
      (if-let [entry (when cache (find @cache key))]
        (val entry)
        (when-let [expanded (expand-macro form env)]
          (when cache (swap! cache assoc key expanded))
          expanded)))))

(defn add-env-syms [ctx syms]
  ;; Discovery and inversion visit the same binding edges. Reuse the child
  ;; environment so both see the same expansion for each source occurrence.
  (let [cache (::local-envs ctx)]
    (reduce (fn [{:keys [env] :as ctx} sym]
              (let [key (when cache (Occurrence. sym env))
                    child (or (when cache (get @cache key))
                              (let [child (bind-locals env [sym])]
                                (when cache (swap! cache assoc key child))
                                child))]
                (assoc ctx :env child)))
            ctx syms)))

(declare has-breakpoints?)

(defn- binding-prefix
  "Walk let* and loop* bindings up to the first suspension. Each initializer
  sees the preceding names, and its own name enters scope only afterwards."
  [ctx bindings]
  (loop [ctx ctx i 0]
    (if (or (= i (count bindings))
            (has-breakpoints? (nth bindings (inc i)) ctx))
      [ctx i]
      (recur (add-env-syms ctx [(nth bindings i)]) (+ i 2)))))

(defn- child-breakpoints? [form ctx]
  (let [head (when (seq? form) (first form))]
    (case head
      (quote var clojure.core/import*) false

      (let* loop*)
      (let [[_ bindings & body] form
            [bound i] (binding-prefix ctx bindings)
            body-ctx (if (= head 'loop*) (dissoc bound :recur-target) bound)]
        (or (< i (count bindings))
            (some #(has-breakpoints? % body-ctx) body)))

      letfn*
      (let [[_ bindings & body] form
            bound (add-env-syms ctx (take-nth 2 bindings))]
        (doseq [init (take-nth 2 (rest bindings))]
          (assert-no-bare-breakpoints! bound init))
        (some #(has-breakpoints? % bound) body))

      try
      (some (fn [clause]
              (if (catch-clause? clause)
                (let [[_ _ local & body] clause
                      bound (add-env-syms ctx [local])]
                  (some #(has-breakpoints? % bound) body))
                (has-breakpoints? clause ctx)))
            (rest form))

      (fn* deftype* reify*)
      (do (assert-no-bare-breakpoints! ctx form) false)

      case* (some #(has-breakpoints? % ctx) (case-expressions (:env ctx) form))
      . (some #(has-breakpoints? % ctx) (member-expressions form))

      (when (coll? form)
        (some #(has-breakpoints? % ctx) form)))))

(defn has-breakpoints?
  [form {:keys [breakpoints recur-target env expansion-cache breakpoint-cache] :as ctx}]
  (let [cache-key (when breakpoint-cache [(Occurrence. form env) (some? recur-target)])]
    (if-let [cached (when cache-key (find @breakpoint-cache cache-key))]
      (val cached)
      (let [head (when (seq? form) (first form))
            ;; A registered breakpoint can itself be a macro (cljs.core/await).
            ;; Resolve it before asking the host compiler to expand it.
            result (cond
                     (and (symbol? head) (contains? breakpoints (var-name env head))) true
                     (and recur-target (= 'recur head)) true
                     ;; Lowering owns this scope. Expanding with-redefs here
                     ;; would mistake its generated thunk for a user callback.
                     (binding-operator? env head) (some #(has-breakpoints? % ctx) (rest form))
                     :else
                     (let [expanded (expansion form env expansion-cache)]
                       (if (and expanded (not (identical? form (first expanded))))
                         (has-breakpoints? (first expanded) ctx)
                         (child-breakpoints? form ctx))))]
        (when cache-key (swap! breakpoint-cache assoc cache-key (boolean result)))
        result))))

(def ^:private pcps-async-sym 'is.simm.partial-cps.async/async)
(def ^:private pcps-dual-sym 'is.simm.partial-cps.async/async+sync)

(defn strip-breakpoints
  "Emit the direct arm with the same lexical discovery and expansion caches
   as inversion. Nested async scopes count as sites only for this pass."
  [form {:keys [breakpoints env] :as ctx}]
  (let [ctx (assoc ctx :direct-breakpoints breakpoints
                   :breakpoints (assoc breakpoints pcps-async-sym true pcps-dual-sym true)
                   :expansion-cache (atom {}) :breakpoint-cache (atom {})
                   ::local-envs (atom {}))]
    (letfn [(site-free? [env f]
              (not (has-breakpoints? f (assoc ctx :env env))))
            (walk-bindings [env bindings]
            ;; sequential let-semantics: each init sees the previous bindings
              (loop [env env, ps (seq (partition 2 bindings)), out []]
                (if-let [[[b e] & more] ps]
                  (let [e' (walk env e)
                        syms (binding-symbols b)]
                    (recur (:env (add-env-syms (assoc ctx :env env) syms)) more (conj out b e')))
                  [env out])))
            (walk-case* [env f]
            ;; only RESULT positions are expressions; test constants must not
            ;; be walked (a list-shaped constant is not a call)
              (if (:js-globals env)
              ;; cljs: (case* test keys-vec vals-vec default)
                (let [[_ test keys-vec vals-vec default] f]
                  (with-meta (list 'case* (walk env test) keys-vec
                                   (mapv #(walk env %) vals-vec) (walk env default))
                    (meta f)))
              ;; clj: (case* ge shift mask default imap & args), imap {hash [const expr]}
              ;; — rebuilt via (empty imap): the compiler depends on the imap's
              ;; map TYPE/ordering for dispatch (a plain {} misdispatches)
                (let [[_ ge shift mask default imap & more] f
                      imap' (reduce-kv (fn [m k [c e]] (assoc m k [c (walk env e)]))
                                       (empty imap) imap)]
                  (with-meta (list* 'case* ge shift mask (walk env default) imap' more)
                    (meta f)))))
            (walk [env f]
              (cond
              ;; verbatim fast path: nothing to rewrite anywhere below
                (site-free? env f) f

                (seq? f)
                (let [head (first f)]
                  (cond
                    (#{'quote 'var} head) f

                    (binding-operator? env head)
                    (with-meta (cons head (map #(walk env %) (rest f))) (meta f))

                    (and (symbol? head)
                         (contains? (:direct-breakpoints ctx) (var-name env head)))
                    (do (assert (= 2 (count f))
                                (str "breakpoint call must have exactly one argument: " f))
                        (walk env (second f)))

                    (and (symbol? head)
                         (= pcps-async-sym (var-name env head)))
                    (with-meta (cons 'do (map #(walk env %) (rest f))) (meta f))

                    (and (symbol? head)
                         (= pcps-dual-sym (var-name env head)))
                    (with-meta (cons 'do (map #(walk env %) (drop 2 f))) (meta f))

                  ;; (. obj member) / (. obj (method args…)) / (. obj method args…):
                  ;; the member position is not call position — never resolve it
                    (= '. head)
                    (let [[_ target & more] f
                          fix (fn [m] (if (seq? m)
                                        (with-meta (cons (first m) (map #(walk env %) (rest m)))
                                          (meta m))
                                        (walk env m)))]
                      (with-meta (list* '. (walk env target) (map fix more)) (meta f)))

                    :else
                    (if-let [[expanded _] (expansion f env (:expansion-cache ctx))]
                      (walk env expanded)
                      (case head
                        (fn* reify* deftype*)
                        (do (assert-no-bare-breakpoints! (assoc ctx :env env) f)
                            f)

                        (let* loop*)
                        (let [[_ bindings & body] f
                              [env' bindings'] (walk-bindings env bindings)]
                          (with-meta
                            (list* head (vec bindings') (map #(walk env' %) body))
                            (meta f)))

                        letfn*
                        (let [[_ bindings & body] f
                              names (take-nth 2 bindings)
                              env' (:env (add-env-syms (assoc ctx :env env) names))]
                          (with-meta
                            (list* 'letfn*
                                   (vec (map-indexed (fn [i x] (if (odd? i) (walk env' x) x))
                                                     bindings))
                                   (map #(walk env' %) body))
                            (meta f)))

                        catch
                        (let [[_ cls b & body] f
                              env' (:env (add-env-syms (assoc ctx :env env) [b]))]
                          (with-meta (list* 'catch cls b (map #(walk env' %) body)) (meta f)))

                        case*
                        (walk-case* env f)

                        (with-meta (apply list (map #(walk env %) f)) (meta f))))))

                (vector? f) (with-meta (mapv #(walk env %) f) (meta f))
                (map? f) (into (empty f) (map (fn [[k v]] [(walk env k) (walk env v)])) f)
                (set? f) (into (empty f) (map #(walk env %)) f)
                :else f))]
      (walk env form))))

(defn can-inline?
  [form]
  (or (not (coll? form)) ; inline non-collection literals and symbols
      ; can't inline sets or maps as they throw 'Duplicate key'
      ; but inlining vectors is fine
      (and (vector? form) (every? can-inline? form))))

(declare invert)
(declare invert-impl)

(defn- helper [ctx params & body]
  (vreset! (::has-helpers? ctx) true)
  (with-meta (list* 'fn* params body) {::helper true}))

(def ^:private inline-continuation-depth 2)

(defn- emit-siblings
  "Split the generated functions at a fixed depth. Each sibling factory
  closes over the live inputs and returns the actual continuation. Recursive
  adapters keep their local letfn target."
  [{:keys [env r e]} entry]
  (let [siblings (volatile! [])
        pending (volatile! [])
        cljs? (:js-globals env)
        js-value (when cljs? (resolve 'cljs.tagged_literals.JSValue))
        read-js (when cljs? (resolve 'cljs.tagged-literals/read-js))]
    (letfn [(defer [f]
              (with-meta '() {::deferred f}))
            (finish [form]
              ;; Each delayed node holds a small adapter whose captures are
              ;; known once its helper and all descendants have been visited.
              (if-let [f (::deferred (meta form))]
                (finish (f))
                (cond
                  (seq? form) (if (#{'quote 'var} (first form))
                                form
                                (with-meta (apply list (map finish form)) (meta form)))
                  (vector? form) (with-meta (mapv finish form) (meta form))
                  (map? form) (with-meta (into (empty form)
                                               (map (fn [[k v]] [(finish k) (finish v)]))
                                               form)
                                (meta form))
                  (set? form) (with-meta (into (empty form) (map finish) form) (meta form))
                  (and cljs? (instance? js-value form)) (read-js (finish (.-val form)))
                  :else form)))
            (bind [{:keys [env] :as scope} syms]
              (-> scope
                  (assoc :env (bind-locals env syms))
                  (update :locals into (map (juxt identity identity) syms))
                  ;; A binding with the same name hides the capture candidate.
                  ;; Nested helpers start with their own snapshot of :locals.
                  (update :candidates #(reduce dissoc % syms))))
            (read-local [{:keys [candidates reads]} sym]
              (when-let [local (get candidates sym)]
                (vswap! reads conj local))
              sym)
            (emit-body [scope forms]
              (mapv #(emit scope %) forms))
            (bind-value [scope sym value]
              (let [tag (when (and cljs? (not (:tag (meta sym))))
                          (if (instance? js-value value)
                            (if (map? (.-val value)) 'object 'array)
                            (or (:tag (meta value))
                                (when (symbol? value) (:tag (meta (get (:locals scope) value)))))))]
                (bind scope [(if tag (vary-meta sym assoc :tag tag) sym)])))
            (emit-bindings [scope [head bindings & body]]
              (let [[scope pairs]
                    (reduce (fn [[scope pairs] [sym value]]
                              [(bind-value scope sym value) (conj pairs sym (emit scope value))])
                            [scope []] (partition 2 bindings))]
                (list* head pairs (emit-body scope body))))
            (emit-fn [scope [head & tail]]
              (let [name (when (symbol? (first tail)) (first tail))
                    scope (if name (bind scope [name]) scope)
                    tail (if name (rest tail) tail)
                    arity (fn [[params & body]]
                            (cons params (emit-body (bind scope (remove #{'&} params)) body)))
                    arities (if (vector? (first tail)) (arity tail) (mapv arity tail))]
                (if name (list* head name arities) (cons head arities))))
            (queue-helper [scope [_ params & body] group]
              (let [adapter (volatile! nil)]
                (vswap! pending conj {:scope scope :params params :body body :group group :adapter adapter
                                      :inline? (< (:depth scope) inline-continuation-depth)})
                (defer #(deref adapter))))
            (visit-helper [{:keys [scope params body inline?] :as block}]
              (let [reads (volatile! #{})
                    depth (if inline? (inc (:depth scope)) 1)
                    scope (bind (assoc scope :reads reads :candidates (:locals scope) :depth depth) params)]
                (assoc block :reads reads :body (emit-body scope body))))
            (emit-helper [{:keys [scope params body reads group adapter inline?]}]
              (let [captures (mapv (:locals scope) (sort @reads))
                    body (mapv finish body)
                    recursive? (some? group)
                    parameters (if recursive? params [])
                    wide? (> (+ (count captures) (count parameters)) 20)]
                (doseq [sym captures] (read-local scope sym))
                (if (and inline? (not wide?))
                  (vreset! adapter (list* 'fn* params body))
                  (vreset! adapter (emit-factory captures params body group parameters wide?)))))
            (emit-factory [captures params body group parameters wide?]
              (let [target (gensym "step")
                    frame (when wide? (gensym "frame"))
                    ;; Recursive targets are only available inside letfn. Pack the
                    ;; remaining captures before constructing its recursive closures.
                    group-refs (when wide? (filter (:names group #{}) captures))
                    closed (when wide? (into [] (remove (:names group #{})) captures))
                    forwarded (if wide? (into (vec group-refs) parameters) (into captures parameters))
                    argv (when (and wide? (>= (count forwarded) 20)) (gensym "argv"))
                    ;; Primitive hints on JVM function arguments select a specialized
                    ;; IFn interface. Keep the hints on locals inside the helper.
                    primitive? #(and (not cljs?)
                                     (#{'boolean 'byte 'char 'short 'int 'long 'float 'double}
                                      (:tag (meta %))))
                    inputs (mapv #(if (primitive? %) (gensym "boxed") %) forwarded)
                    unpack (fn [v syms]
                             (mapcat (fn [i sym] [sym (list 'clojure.core/nth v i)]) (range) syms))
                    hinted (mapcat (fn [sym arg] (when (not= sym arg) [sym arg]))
                                   forwarded inputs)
                    bindings (concat (when wide? (unpack frame closed))
                                     (when argv (unpack argv inputs))
                                     hinted)
                    body (if (seq bindings) [(list* 'let* (vec bindings) body)] body)
                    ;; A wide continuation closes over its frame, even when
                    ;; the live locals exceed the JVM constructor slot limit.
                    body (if group body [(list* 'fn* params body)])
                    args (if wide? (into [frame] (if argv [argv] inputs)) inputs)
                    call (cond
                           (and wide? group)
                           (list* target frame (if argv [forwarded] forwarded))
                           wide? (list target closed)
                           :else (list* target forwarded))]
                (vswap! siblings conj target (list* 'fn* args body))
                (when (and group wide?)
                  (vswap! (:frames group) conj frame closed))
                (if group (list 'fn* params call) call)))
            (emit-letfn [scope [head bindings & body]]
              (let [pairs (partition 2 bindings)
                    names (mapv first pairs)
                    scope (bind scope names)
                    frames (volatile! [])
                    group {:names (set names) :frames frames}
                    compiler-owned? (some (comp ::helper meta second) pairs)
                    pairs (mapv (fn [[sym f]]
                                  [sym (if (::helper (meta f))
                                         (queue-helper scope f group)
                                         (emit scope f))])
                                pairs)
                    body (emit-body scope body)]
                (if compiler-owned?
                  ;; SCI accepts letfn declarations and handles their recursion.
                  (defer (fn []
                           (let [decls (mapv (fn [[sym f]] (cons sym (rest (finish f)))) pairs)
                                 result (list* 'clojure.core/letfn decls body)]
                             (if (seq @frames) (list 'let* @frames result) result))))
                  (list* head (into [] cat pairs) body))))
            (emit-case [scope form]
              (if cljs?
                (let [[head test keys values default] form]
                  (list head (emit scope test) keys (emit-body scope values) (emit scope default)))
                (let [[head test shift mask default table & opts] form]
                  (list* head (emit scope test) shift mask (emit scope default)
                         (reduce-kv (fn [out k [test value]]
                                      (assoc out k [test (emit scope value)]))
                                    (empty table) table)
                         opts))))
            (emit-list [{:keys [env locals] :as scope} [head & tail :as form]]
              (if (::helper (meta form))
                (queue-helper scope form nil)
                (case head
                  (quote var clojure.core/import*) form
                  (let* loop*) (emit-bindings scope form)
                  letfn* (emit-letfn scope form)
                  fn* (emit-fn scope form)
                  try (cons head
                            (mapv (fn [clause]
                                    (if (catch-clause? clause)
                                      (let [[_ type sym & body] clause
                                            local (if cljs? sym (vary-meta sym assoc :tag type))]
                                        (list* 'catch type sym (emit-body (bind scope [local]) body)))
                                      (emit scope clause)))
                                  tail))
                  case* (emit-case scope form)
                  ;; Type methods only see their fields. Reify methods on
                  ;; the JVM can close over the enclosing lexical scope.
                  (deftype* defrecord*) form
                  reify* (cons head
                               (mapv (fn [x]
                                       (if (and (seq? x) (vector? (second x)))
                                         (let [[method params & body] x]
                                           (with-meta (list* method params (emit-body (bind scope params) body))
                                             (meta x)))
                                         x))
                                     tail))
                  new (list* head (first tail) (emit-body scope (rest tail)))
                  . (let [[object member & args] tail
                          member (if (seq? member)
                                   (cons (first member) (emit-body scope (rest member)))
                                   member)]
                      (list* head (emit scope object) member (emit-body scope args)))
                  def (list* head (first tail) (emit-body scope (rest tail)))
                  (if-let [[expanded _] (when-not (contains? locals head)
                                          (expand-macro form env))]
                    (emit scope expanded)
                    (apply list (emit-body scope form))))))
            (emit [scope form]
              (cond
                (symbol? form)
                (do
                  ;; CLJS also resolves dotted symbols through their local root.
                  (when (and cljs? (:reads scope) (not (namespace form))
                             (not (contains? (:locals scope) form)))
                    (when-let [dot (first (keep-indexed #(when (= %2 \.) %1) (name form)))]
                      (read-local scope (symbol (subs (name form) 0 dot)))))
                  (read-local scope form))

                (seq? form) (let [out (emit-list scope form)]
                              (if (or (coll? out) (symbol? out))
                                (with-meta out (merge (dissoc (meta form) ::helper) (meta out)))
                                out))
                (vector? form) (with-meta (emit-body scope form) (meta form))
                (map? form) (with-meta (into (empty form)
                                             (map (fn [[k v]] [(emit scope k) (emit scope v)]))
                                             form)
                              (meta form))
                (set? form) (with-meta (into (empty form) (map #(emit scope %)) form) (meta form))
                (and cljs? (instance? js-value form)) (read-js (emit scope (.-val form)))
                :else form))]
      (let [env (dissoc env ::in-cps-transform)
            syms (if cljs?
                   ;; Methods can read and assign their fields after suspension.
                   ;; The sibling helper stays inside the method's receiver scope.
                   (keep (fn [[sym {:keys [field tag]}]]
                           (when-not field
                             (if (symbol? tag) (vary-meta sym assoc :tag tag) sym)))
                         (:locals env))
                   (filter (fn [sym]
                             (and (symbol? sym)
                                  (not (some #(get (meta sym) %) [:unsynchronized-mutable :volatile-mutable]))))
                           (keys env)))
            locals (into {r r e e} (map (juxt identity identity)) syms)
            entry (emit {:env env :locals locals :depth 0} entry)
            ;; Stop traversal at a helper boundary and visit its body from a
            ;; worklist. Reverse discovery order gives child adapters first.
            blocks (loop [blocks []]
                     (if-let [block (peek @pending)]
                       (do (vswap! pending pop)
                           (recur (conj blocks (visit-helper block))))
                       blocks))]
        (doseq [block (rseq blocks)]
          (emit-helper block))
        (let [entry (finish entry)]
          (if (seq @siblings)
            (list 'let* @siblings entry)
            entry))))))

(defn resolve-sequentially [ctx coll then]
  (let [[syncs [asn & others]] (split-with #(not (has-breakpoints? % ctx)) coll)]
    (if asn
      (let [syncs (map #(if (can-inline? %) [%] [(gensym) %]) syncs)
            sync-bindings (->> syncs (filter second) (mapcat identity))
            async-binding (with-meta (gensym) (meta asn))
            cont (gensym "cont")]
        `(let* [~@sync-bindings
                ~cont ~(helper ctx [async-binding]
                               (resolve-sequentially
                                (dissoc ctx :sync-recur?) others
                                #(then `[~@(map first syncs) ~async-binding ~@%])))]
               ~(invert-impl (assoc ctx :r cont) asn)))
      (then coll))))

(defonce ^{:doc "Macro-time registry: fully qualified var symbol -> restorer and
  optional entry capture symbols. See
  `register-binding-restorer!`."}
  binding-restorers
  (atom {}))

(defn register-binding-restorer!
  "When a continuation fires after the `binding` form that bound `var-sym`
  was entered, the var is restored to `(restorer saved current entered)`
  instead of to `saved`: `saved` is its value outside the form, `entered` the
  value the form bound, `current` its value when the continuation fires.

  The default — plain `saved` — is right for a var that is lexical state.
  It is wrong for a var the continuation's runner binds from outside (e.g. an
  execution context resumed in a different world than the one the form was
  entered in): restoring `saved` would pull the continuation back into the
  old world. Such a var registers a restorer that keeps `current` and puts
  back only what the binding form changed — which `entered` tells apart from
  a form that meant to switch the var to something else entirely (then
  `saved` is still right).

  With `capture-sym`, `(capture saved)` runs once at lexical binding entry,
  after all outer var values are saved and before any binding initializer
  runs. Its result replaces `saved` in later restorer calls. This entry
  capture is independent of registered binding-scope capture on suspension.
  These hooks apply only to binding forms whose bodies contain CPS
  breakpoints; other binding forms retain ordinary binding semantics.

  All arguments are fully qualified symbols; call this before the forms
  that bind the var are macro-expanded."
  ([var-sym restorer-sym]
   (register-binding-restorer! var-sym restorer-sym nil))
  ([var-sym restorer-sym capture-sym]
   (swap! binding-restorers assoc var-sym {:restorer restorer-sym :capture capture-sym})
   nil))

(defonce ^{:doc "Macro-time scope adapters for embedder-owned binding values."}
  binding-scopes (atom {}))

(defn register-binding-scope!
  "Carry an embedder-owned lexical scope through trampoline bounces.
  capture is unary; restore receives captured data and the runner's current value.
  Register qualified symbols before compiling forms that bind var-sym.
  Restore receives the actual runner value, so captured lexical data need not
  capture execution authority."
  [var-sym capture-sym restore-sym]
  (swap! binding-scopes assoc var-sym {:capture capture-sym :restore restore-sym})
  nil)

(defn- scope-descriptor [var-sym {:keys [capture restore]}]
  (let [state (gensym "state") value (gensym "value") f (gensym "f")]
    `[(fn [] (~capture ~var-sym))
      (fn [~state] (~restore ~state ~var-sym))
      (fn [~value ~f] (~'binding [~var-sym ~value] (~f)))]))

(defn- legacy-restoring-continuation
  "Restore bindings around the continuation and every Thunk it returns."
  [ctx binding-sym var-syms restored k]
  (let [restored-syms (map #(gensym (str (name %) "-restored__")) var-syms)
        rebind (gensym "rebind__")
        f (gensym "f")
        x (gensym "result")
        v (gensym "value")]
    (helper
     ctx [v]
     `(let* [~@(interleave restored-syms restored)]
            (letfn* [~rebind
                     ~(helper
                       ctx [f]
                       `(~binding-sym [~@(interleave var-syms restored-syms)]
                                      (let* [~x (~f)]
                                            (if (is.simm.partial-cps.runtime/thunk? ~x)
                                              (is.simm.partial-cps.runtime/->thunk
                                               ~(helper ctx [] `(~rebind ~(helper ctx [] `(is.simm.partial-cps.runtime/force-thunk ~x)))))
                                              ~x))))]
                    (~rebind ~(helper ctx [] `(~k ~v))))))))

(defn- restoring-continuation [ctx binding-sym var-syms restored k frame scoped]
  (if (empty? scoped)
    (legacy-restoring-continuation ctx binding-sym var-syms restored k)
    (let [values (mapv #(gensym (str (name %) "-restored")) var-syms)
          pairs (map vector var-syms values)
          managed (filter #(contains? scoped (first %)) pairs)
          ordinary (remove #(contains? scoped (first %)) pairs)
          value (gensym "value")
          resume (helper ctx [value]
                         `(~binding-sym [~@(mapcat identity managed)
                                         is.simm.partial-cps.runtime/*scope-frame* ~frame]
                                        (~k ~value)))]
      (helper ctx [value]
              `(let* [~@(interleave values restored)]
                     (~(if (seq ordinary)
                         (legacy-restoring-continuation ctx binding-sym (map first ordinary) (map second ordinary) resume)
                         resume)
                      ~value))))))

(defn handle-binding-form
  "Handle binding/with-redefs forms to restore bindings in continuations.

  Intercepts binding forms BEFORE macro expansion to wrap continuations with
  binding restoration. This ensures that when continuations fire after the
  binding scope exits, they restore the outer bindings that were active before
  the binding form was entered."
  [{:keys [r e env] :as ctx} form]
  (let [[macro-sym bindings & body] form
        binding-pairs (partition 2 bindings)
        var-syms (map first binding-pairs)
        ;; Generate symbols to save current values
        saved-syms (map #(gensym (str (name %) "-saved__")) var-syms)
        restorers (map #(get @binding-restorers (var-name env %)) var-syms)
        captured-syms (map (fn [saved {:keys [capture]}]
                             (if capture (gensym "binding-captured__") saved))
                           saved-syms restorers)
        ;; Generate wrapped continuation symbols
        wrapped-r (gensym "binding-restore-r__")
        wrapped-e (gensym "binding-restore-e__")
        ;; Use plain 'binding' symbol for restoration (works in both CLJ and CLJS)
        binding-sym 'binding
        ;; the values the form binds, evaluated once before it is entered
        ;; (as `binding` evaluates every init before pushing any)
        entered-syms (map #(gensym (str (name %) "-entered__")) var-syms)
        scoped (into {} (keep (fn [v]
                                (when-let [adapter (get @binding-scopes (var-name env v))]
                                  [v adapter])) var-syms))
        frame (gensym "scope-frame")
        descriptors (into {} (map (fn [[v adapter]]
                                    [(list 'quote (var-name env v)) (scope-descriptor v adapter)]) scoped))
        ;; what each var is restored to (see `register-binding-restorer!`)
        restored (map (fn [var-sym saved entered {:keys [restorer]}]
                        (if restorer
                          `(~restorer ~saved ~var-sym ~entered)
                          saved))
                      var-syms captured-syms entered-syms restorers)]
    (if (has-breakpoints? `(do ~@body) ctx)
      ;; Body has breakpoints - need to wrap continuations.
      ;; IMPORTANT: Do NOT macro-expand the binding form into push/pop-thread-bindings
      ;; and then CPS-transform the expansion. That causes push on Thread A but pop
      ;; (via CPS finally) on Thread B when await suspends — "Pop without matching push".
      ;; Instead, wrap the CPS-transformed body in the original binding form so that
      ;; push/pop are balanced on the calling thread. When await suspends, the binding
      ;; scope exits normally. Continuations fire outside this scope; wrapped-r/wrapped-e
      ;; restore outer binding values.
      `(let [~@(interleave saved-syms var-syms)
             ~@(mapcat (fn [saved captured {:keys [capture]}]
                         (when capture [captured `(~capture ~saved)]))
                       saved-syms captured-syms restorers)
             ~@(interleave entered-syms (map second binding-pairs))
             ~@(when (seq scoped)
                 [frame `(merge is.simm.partial-cps.runtime/*scope-frame* ~descriptors)])
             ;; Wrapped resolve/reject - restore the outer bindings for the
             ;; rest of the computation, see `restoring-continuation`
             ~wrapped-r ~(restoring-continuation ctx binding-sym var-syms restored r frame scoped)
             ~wrapped-e ~(restoring-continuation ctx binding-sym var-syms restored e frame scoped)]
         ;; Establish bindings for sync execution, CPS-transform just the body
         ;; Use invert-impl (not invert) to preserve the expansion-cache and
         ;; breakpoint-cache across binding form boundaries. Each DOM element
         ;; macro creates binding forms (with-parent-addr, with-slot), and
         ;; resetting the cache at each level caused exponential re-expansion.
         (~macro-sym [~@(interleave var-syms entered-syms)]
                     ~(let [body (invert-impl (assoc ctx :r wrapped-r :e wrapped-e)
                                              `(do ~@body))]
                        (if (seq scoped)
                          `(~binding-sym [is.simm.partial-cps.runtime/*scope-frame* ~frame] ~body)
                          body))))
      ;; No breakpoints in body - just expand normally
      (recur ctx
             (apply (if (:js-globals env)
                      (resolve (:name (resolve-macro-var-cljs env macro-sym)))
                      (resolve env macro-sym))
                    form env (rest form))))))

(defn- macro-operator? [env head]
  (when (symbol? head)
    (if (:js-globals env)
      (:macro (resolve-macro-var-cljs env head))
      (:macro (meta (resolve env head))))))

(defn- special-operator? [head]
  (or (special-symbol? head) (#{'let 'letfn 'loop 'fn} head)))

(defn- initializer-form [{:keys [env breakpoints expansion-cache] :as ctx} form]
  (let [head (when (seq? form) (first form))]
    (if (and (not (binding-operator? env head))
             (not (contains? breakpoints (var-name env head)))
             (macro-operator? env head))
      (recur ctx (first (expansion form env expansion-cache)))
      form)))

(defn- direct-invocation? [{:keys [env breakpoints]} form]
  (and (seq? form)
       (let [head (first form)]
         (and (not (special-operator? head))
              (not (binding-operator? env head))
              (not (contains? breakpoints (var-name env head)))))))

(defn- emit-breakpoint [ctx form handler args]
  (let [resume (gensym "resume")
        reject (gensym "reject")
        eager? (::eager-arguments (meta handler))
        arguments (if eager? (mapv (fn [_] (gensym "argument")) args) args)]
    `(let [~@(when eager? (interleave arguments args))
           ~resume (is.simm.partial-cps.runtime/scope-continuation ~(:r ctx))
           ~reject (is.simm.partial-cps.runtime/scope-continuation ~(:e ctx))]
       ~((handler (assoc ctx :form form) resume reject) arguments))))

(defn- offer-statement [{:keys [env breakpoints statement-offer r] :as ctx} form]
  (when (and statement-offer (seq? form))
    (when-let [handler (some-> (get breakpoints (var-name env (first form))) resolve)]
      (when (and (::eager-arguments (meta handler))
                 (not-any? #(has-breakpoints? % (dissoc ctx :recur-target)) (rest form)))
        (when-let [emit (statement-offer ctx form)]
          (let [args (mapv (fn [_] (gensym "argument")) (rest form))]
            `(let* [~@(interleave args (rest form))]
                   (if (and (empty? is.simm.partial-cps.runtime/*scope-frame*) ~(emit args))
                     (~r nil)
                     ~(emit-breakpoint ctx form handler args)))))))))

(defn- statements [forms]
  ;; Macros such as doseq put their body in a do before the loop's recur.
  ;; A nonempty do has no lexical scope, so its statements share the suffix.
  (mapcat (fn [form]
            (if (and (seq? form) (= 'do (first form)) (next form))
              (statements (rest form))
              [form]))
          forms))

(defn invert-impl
  "Internal implementation of invert. Assumes expansion-map is already in ctx."
  [{:keys [r             ; symbol of continuation function (resolve)
           e             ; symbol of error handling function (raise)
           sync-recur?   ; indicates when synchronous recur is possible
           recur-target  ; symbol of asynchronous recur function if any
           breakpoints   ; map of symbols that break flow to symbols of handlers
           env           ; the current macroexpansion environment
           expansion-map] ; map of original forms to their expansions
    :as ctx}
   form]
  (let [[head & tail] (when (seq? form) form)
        all-ex (if (:js-globals env) :default `Throwable)]
    (cond
      (not (has-breakpoints? form ctx))
      `(~r ~form)

      ;; Special handling for binding/with-redefs BEFORE macro expansion
      (binding-operator? env head)
      (handle-binding-form ctx form)

      ;; Check if this is a macro and expand it — UNLESS it is a registered breakpoint.
      ;; A breakpoint that is ALSO a macro (e.g. `cljs.core/await` on cljs >= 1.12) must be
      ;; dispatched to its handler (the breakpoint clause below), NOT macroexpanded.
      (and (not (contains? breakpoints (var-name env head)))
           (macro-operator? env head))
      (recur ctx (first (expansion form env (:expansion-cache ctx))))

      (and (special-operator? head)
           (not (and (#{'catch 'finally} head) (local-name? env head))))
      (case head

        (quote var clojure.core/import*)
        `(~r ~form)

        (fn* fn deftype* reify*)
        (do (assert-no-bare-breakpoints! ctx form)
            `(~r ~form))

        if
        (let [[con left right & unexpected-others] tail
              cont (gensym "cont")]
          (if (has-breakpoints? con ctx)
            (let [ctx' (dissoc ctx :sync-recur?)
                  condition (gensym "condition")]
              `(let* [~cont ~(helper ctx [condition]
                                     `(if ~condition ~(invert-impl ctx' left)
                                          ~(invert-impl ctx' right) ~@unexpected-others))]
                     ~(invert-impl (assoc ctx :r cont) con)))
            `(if ~con ~(invert-impl ctx left) ~(invert-impl ctx right))))

        case*
        ;; Handle both CLJ and CLJS case* formats
        ;; CLJ: (case* ge shift mask default imap ...)
        ;;      where imap is {hash [test-constant result-expr], ...}
        ;; CLJS: (case* test-expr [[k1] [k2] ...] [v1 v2 ...] default)
        ;;       where keys are vectors of matching values, vals are corresponding expressions
        (if (:js-globals env)
          ;; CLJS format: (case* test-expr [[k1] [k2] ...] [v1 v2 ...] default)
          ;; Only 4 args: test-expr, keys-vec, vals-vec, default
          (let [[test-expr keys-vec vals-vec default-expr] tail
                ;; Transform each value expression to call r
                inverted-vals (mapv #(invert-impl ctx %) vals-vec)
                ;; Transform default expression
                inverted-default (invert-impl ctx default-expr)]
            `(case* ~test-expr ~keys-vec ~inverted-vals ~inverted-default))
          ;; CLJ format: preserve the compiler dispatch table ordering/comparator.
          (let [[ge shift mask default imap & args] tail
                imap (reduce-kv #(assoc %1 %2 (update %3 1 (fn [v] (invert-impl ctx v))))
                                (empty imap) imap)]
            `(case* ~ge ~shift ~mask ~(invert-impl ctx default) ~imap ~@args)))

        let*
        (let [bindings-vec (first tail)
              [updated-ctx i] (binding-prefix ctx bindings-vec)
              [[sym asn] & others] (partition 2 (subvec bindings-vec i))]
          `(let* ~(subvec bindings-vec 0 i)
                 ~(if sym
                    (let [suffix (invert-impl
                                  (add-env-syms (dissoc updated-ctx :sync-recur?) [sym])
                                  (if (seq others)
                                    `(let* [~@(mapcat identity others)] ~@(rest tail))
                                    `(do ~@(rest tail))))
                          consume (fn [value] `(let* [~sym ~value] ~suffix))
                          initializer (initializer-form updated-ctx asn)]
                      (if (direct-invocation? updated-ctx initializer)
                        ;; An invocation has one result edge. Bind that result in
                        ;; the operand continuation instead of allocating a join.
                        (resolve-sequentially updated-ctx initializer #(consume (seq %)))
                        (let [cont (gensym "cont")
                              value (gensym "value")]
                          `(let* [~cont ~(helper ctx [value] (consume value))]
                                 ~(invert-impl (assoc updated-ctx :r cont) initializer)))))
                    (invert-impl updated-ctx `(do ~@(rest tail))))))

        letfn*
        `(letfn* ~(first tail)
                 ~(invert-impl (add-env-syms ctx (->> tail first (partition 2) (map first)))
                               `(do ~@(rest tail))))

        do
        (let [forms (if (:statement-offer ctx) (statements tail) tail)
              [syncs [asn & others]] (split-with #(not (has-breakpoints? % ctx)) forms)
              cont (gensym "cont")]
          (if asn
            `(do ~@syncs
                 ~(if others
                    (let [statement-ctx (assoc ctx :r cont)]
                      ;; Both completions enter the same lowered suffix, including
                      ;; its loop transfer, lexical cleanup and exception handlers.
                      `(let* [~cont ~(helper ctx [(gensym "_")]
                                             (invert-impl (dissoc ctx :sync-recur?) `(do ~@others)))]
                             ~(or (offer-statement statement-ctx asn)
                                  (invert-impl statement-ctx asn))))
                    (invert-impl ctx asn)))
            `(~r ~form)))

        loop*
        (let [[binds & body] tail
              bind-names (take-nth 2 binds)
              [updated-ctx i] (binding-prefix ctx binds)]
          (cond
            (< i (count binds))
            (invert-impl ctx `(let [~@binds]
                                (loop [~@(interleave bind-names bind-names)]
                                  ~@body)))

            (some #(has-breakpoints? % (dissoc updated-ctx :recur-target)) body)
            (let [recur-target (gensym "recur")]
              `(letfn* [~recur-target
                        ~(helper ctx (vec bind-names)
                                   ;; A bounce runs outside the original try.
                                   ;; Its rejection target belongs to the loop's declaration.
                                 `(try
                                    (loop* [~@(interleave bind-names bind-names)]
                                           ~(invert-impl (assoc updated-ctx
                                                                :sync-recur? true
                                                                :recur-target recur-target)
                                                         `(do ~@body)))
                                    (catch ~all-ex error# (~e error#))))]
                       (let* [~@binds] (~recur-target ~@bind-names))))

            :else `(~r ~form)))

        recur
        (cond
          (and sync-recur? (not (has-breakpoints? form (dissoc ctx :recur-target))))
          form

          recur-target
          ;; A bounce transfers control to the next iteration. Evaluate its
          ;; operands in the current iteration's binding and error scopes.
          (resolve-sequentially ctx tail
                                (fn [args]
                                  (let [values (mapv (fn [_] (gensym "recur-value")) args)]
                                    `(let* [~@(interleave values args)]
                                           (is.simm.partial-cps.runtime/->thunk
                                            ~(helper ctx [] `(~recur-target ~@values)))))))

          :else (throw (ex-info "Can't recur outside loop" {:form form})))

        try
        (let [ctx (dissoc ctx :sync-recur?)
              catch-or-finally? #(and (seq? %) (#{'catch 'finally} (first %)))
              [body cfs] (split-with #(not (catch-or-finally? %)) tail)
              [catches finally] (if (->> cfs last first (= 'finally))
                                  [(drop-last cfs) (rest (last cfs))]
                                  [cfs])
              fin-do (gensym "finally-do")
              fin (gensym "finally")
              fin-throw (gensym "finally-throw")
              cat (gensym "catch")
              v (gensym) t (gensym)]
          `(let* [~fin-do ~(helper ctx [v t]
                                   `(try ~(invert-impl ctx `(do ~@finally (if ~t (throw ~t) ~v)))
                                         (catch ~all-ex t# (~e t#))))
                  ~fin ~(helper ctx [v] `(~fin-do ~v nil))
                  ~fin-throw ~(helper ctx [t] `(~fin-do nil ~t))
                  ~cat ~(helper ctx [t]
                                `(try
                                   (try (throw ~t)
                                        ~@(map (fn [[sym cls bnd & body]]
                                                 `(~sym ~cls ~bnd
                                                        ~(invert-impl
                                                          (assoc (add-env-syms ctx [bnd]) :r fin :e fin-throw)
                                                          `(do ~@body))))
                                               catches))
                                   (catch ~all-ex t# (~fin-do nil t#))))]
                 (try ~(invert-impl (assoc ctx :r fin :e cat) `(do ~@body))
                      (catch ~all-ex t# (~cat t#)))))

        throw
        (resolve-sequentially ctx tail (fn [args] `(throw ~@args)))

        new
        (let [[cls & args] tail]
          (resolve-sequentially ctx args (fn [args] `(~r (new ~cls ~@args)))))

        .
        (let [[subject second] tail
              [method & args] (if (seq? second) second (rest tail))]
          (if (symbol? subject)
            (resolve-sequentially ctx args
                                  (fn [args] `(~r (. ~subject ~method ~@args))))
            (resolve-sequentially ctx `[~subject ~@args]
                                  (fn [[subject & args]]
                                    `(~r (. ~subject ~method ~@args))))))

        set!
        (let [[subject & args] tail
              [_ object & field-args] (when (and (seq? subject)
                                                 (= '. (first subject)))
                                        subject)]
          (if (and object (has-breakpoints? object ctx))
            (resolve-sequentially ctx [object args]
                                  (fn [[object args]] `(~r (set! (. ~object ~@field-args) ~@args))))
            (resolve-sequentially ctx args
                                  (fn [args] `(~r (set! ~subject ~@args))))))

        def
        (let [[name & value] tail]
          (if (has-breakpoints? (first value) ctx)
            (resolve-sequentially ctx value
                                  (fn [value] `(~r (def ~name ~@value))))
            `(~r ~form)))

        (monitor-enter monitor-exit)
        (throw (ex-info (str "Cannot use " head " with async breakpoints. "
                             "Holding a lock across an await point would cause deadlocks. "
                             "Consider using an atom, ref, or agent instead.")
                        {:form form :special-form head}))

        (throw (ex-info (str "Unsupported special symbol [" head "]")
                        {:unknown-special-form head :form form})))

      ;; Invoke termination handler, e.g. do-await
      (contains? breakpoints (var-name env head))
      ;; The handler also gets the call form itself as :form, so it can tell
      ;; call sites apart. (meta form) has :line and :column for a call that
      ;; was READ from source; a call produced by another macro has none
      ;; (syntax-quote strips them), never a wrong one. There is no :file:
      ;; a site key needs the namespace as well, or the form itself.
      (let [handler (resolve (breakpoints (var-name env head)))]
        (resolve-sequentially ctx (rest form) #(emit-breakpoint ctx form handler %)))

      (seq? form)
      (resolve-sequentially ctx form (fn [form] `(~r ~(seq form))))

      (vector? form)
      (resolve-sequentially ctx form (fn [form] `(~r ~(with-meta (vec form) (meta form)))))

      (set? form)
      (resolve-sequentially ctx form (fn [form] `(~r ~(with-meta (set form) (meta form)))))

      (map? form)
      (resolve-sequentially ctx (mapcat identity form)
                            (fn [form] `(~r ~(with-meta (apply array-map form) (meta form)))))

      :else (throw (ex-info (str "Unsupported form [" form "]")
                            {:form form})))))

(defn invert
  "CPS inversion with caching.
   Creates caches that persist across the entire inversion:
   - local-envs: shares lexical extensions between discovery and lowering
   - expansion-cache: avoids re-expanding the same macros
   - breakpoint-cache: avoids re-traversing the same sub-trees in has-breakpoints?
   Also tags the env with ::in-cps-transform so macros can detect they are being
   expanded inside a CPS transformation and skip unnecessary branches.

    An optional `:statement-offer` receives the context and an eager
    breakpoint in statement position. It may return an emitter of an
    expression over the already evaluated arguments. A truthy result means
    the statement completed synchronously. Its continuation receives nil
    because the result is discarded. Refusal must leave the effect unperformed.
    The ordinary handler then receives the same arguments and continuation.
    An installed lexical scope adapter uses the ordinary breakpoint path."
  [ctx form]
  (let [expansion-cache (or (:expansion-cache ctx) (atom {}))
        breakpoint-cache (or (:breakpoint-cache ctx) (atom {}))
        has-helpers? (volatile! false)
        ctx-with-cache (assoc ctx
                              ::has-helpers? has-helpers?
                              ::local-envs (atom {})
                              :expansion-cache expansion-cache
                              :breakpoint-cache breakpoint-cache)
        ;; Tag the env so macros can detect CPS context and optimize their expansion.
        ;; For example, DOM element macros can skip fallback branches that are dead code
        ;; inside a CPS-transformed body.
        ctx-with-flag (update ctx-with-cache :env assoc ::in-cps-transform true)]
    (let [entry (invert-impl ctx-with-flag form)]
      (if @has-helpers?
        (emit-siblings ctx-with-flag entry)
        entry))))
