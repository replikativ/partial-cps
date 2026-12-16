(ns is.simm.partial-cps.compiler-macro-test
  (:refer-clojure :exclude [await])
  (:require [cljs.test :refer-macros [deftest is]]
            [is.simm.partial-cps.async :refer [await]]
            [is.simm.partial-cps.compiler-macro :refer [twice]])
  (:require-macros [is.simm.partial-cps.async :refer [async with-trampoline]]))

(defn- immediate [value]
  (fn [resolve _] (resolve value)))

(deftest a-compiler-macro-returning-its-form-compiles-as-a-call
  ;; Expanding (twice v) gave (twice v) again, and the CPS transform expanded
  ;; it until the stack overflowed, failing the build.
  (let [result (atom nil)]
    (with-trampoline
      ((async (let [v (await (immediate 21))]
                [(twice v) (twice 4)]))
       #(reset! result [:ok %]) #(reset! result [:error %])))
    (is (= [:ok [42 8]] @result))))
