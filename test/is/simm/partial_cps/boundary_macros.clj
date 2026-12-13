(ns is.simm.partial-cps.boundary-macros
  (:require [is.simm.partial-cps.async :as a]
            [is.simm.partial-cps.ioc :as ioc]))

(defmacro hidden-await [task]
  (list 'is.simm.partial-cps.async/await task))

(defmacro rejection [form]
  (try
    (ioc/invert {:env &env :breakpoints a/breakpoints :r (gensym) :e (gensym)} form)
    nil
    (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defmacro await-when-bound [sym task]
  (if (contains? (if (:js-globals &env) (:locals &env) &env) sym)
    (list 'is.simm.partial-cps.async/await task)
    :unbound))
