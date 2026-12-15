(ns is.simm.partial-cps.all-test
  (:require #?(:clj [clojure.test :refer [deftest is]]
               :cljs [cljs.test :refer-macros [deftest is]])
            [is.simm.partial-cps.async :as a]))

(deftest one-completion-per-input
  (let [resume (atom nil)
        results (atom [])
        gather (a/all [(fn [ok fail] (ok :first) (ok :again) (fail :late))
                       (fn [ok _] (reset! resume ok) nil)])]
    (gather #(swap! results conj %) #(swap! results conj [:error %]))
    (is (empty? @results))
    (@resume :second)
    (is (= [[:first :second]] @results))))

(deftest thrown-input-rejects
  (let [error (ex-info "failed read" {})
        result (atom nil)]
    ((a/all [(fn [_ _] (throw error))]) #(reset! result %) #(reset! result %))
    (is (identical? error @result))))
