(ns is.simm.partial-cps.sibling-test
  (:refer-clojure :exclude [await])
  (:require #?(:clj [clojure.test :refer [deftest is testing]]
               :cljs [cljs.test :refer-macros [deftest is testing]])
            #?(:clj [is.simm.partial-cps.async :refer [async await with-trampoline]]
               :cljs [is.simm.partial-cps.async :refer [await]])
            #?(:clj [is.simm.partial-cps.sibling-test-macros
                     :refer [immediate-chain wide-frame wide-loop implicit-local]]))
  #?(:cljs (:require-macros [is.simm.partial-cps.async :refer [async with-trampoline]]
                            [is.simm.partial-cps.sibling-test-macros
                             :refer [immediate-chain wide-frame wide-loop implicit-local]])))

(defn- immediate [value]
  (fn [resolve _] (resolve value)))

(defn- start [body]
  (let [result (atom [])]
    (with-trampoline
      (body #(swap! result conj [:ok %]) #(swap! result conj [:error %])))
    result))

(deftest branch-results-join-with-their-lexical-captures
  (doseq [branch [true false]]
    (let [outer :outer hidden :from-macro
          result (start (async
                         (let [before (fn ([] outer) ([outer] outer))
                               value (if (await (immediate branch))
                                       (let [{:keys [outer]} {:outer :left}]
                                         (await (immediate outer)))
                                       (let [[outer] [:right]]
                                         (await (immediate outer))))
                               outer (await (immediate value))]
                           [(before) (before :argument) outer (implicit-local)
                            ((fn [] outer))])))]
      (is (= [[:ok [:outer :argument (if branch :left :right) :from-macro
                    (if branch :left :right)]]]
             @result)))))

(deftest a-wide-parked-frame-can-be-resumed-independently
  (let [parked (atom nil)
        result (start (wide-frame (fn [resolve _] (reset! parked resolve))))]
    (is (empty? @result))
    (is (some? @parked))
    (doseq [value [:first :second :first]]
      (with-trampoline (@parked value)))
    (is (= (mapv (fn [v] [:ok (into [v] (range 24))]) [:first :second :first])
           @result))))

(deftest a-wide-recursive-target-carries-its-closed-and-iteration-values
  (let [parked (atom nil)
        result (start (wide-loop (fn [r _] (reset! parked r))))]
    (is (empty? @result))
    (with-trampoline (@parked 20))
    (is (= [[:ok (vec (concat [20] (range 1 20) (range 24)))]] @result))))

(deftest loop-switches-between-native-recur-and-suspended-bounces
  (let [parked (atom nil)
        failure (ex-info "after bounce" {})
        result (start
                (async
                 (try
                   (loop [n 0]
                     (cond
                       (< n 10000) (recur (inc n))
                       (= n 10000) (recur (await (fn [resolve _] (reset! parked resolve))))
                       :else (throw failure)))
                   (catch #?(:clj Throwable :cljs :default) e e))))]
    (is (empty? @result))
    (with-trampoline (@parked 10001))
    (is (= [[:ok failure]] @result))))

(deftest both-outcomes-survive-a-suspended-finally
  (doseq [reject? [false true]]
    (let [body-callbacks (atom nil)
          cleanup (atom nil)
          events (atom [])
          failure (ex-info "rejected body" {})
          result (start
                  (async
                   (try
                     (await (fn [r e] (reset! body-callbacks [r e])))
                     (catch #?(:clj Throwable :cljs :default) error
                       (swap! events conj [:catch error])
                       :handled)
                     (finally
                       (swap! events conj :enter)
                       (swap! events conj
                              (await (fn [r _] (reset! cleanup r))))))))]
      (testing (if reject? "deferred rejection" "deferred success")
        (with-trampoline
          (if reject? ((second @body-callbacks) failure) ((first @body-callbacks) :value)))
        (is (empty? @result))
        (is (= (if reject? [[:catch failure] :enter] [:enter]) @events))
        (with-trampoline (@cleanup :leave))
        (is (= [[:ok (if reject? :handled :value)]] @result))
        (is (= :leave (peek @events)))))))

(deftest literals-and-methods-can-use-resumed-locals
  (let [source :source
        method (start (async
                       (let [value (await (immediate :resumed))
                             object (reify Object (toString [_] (str source value)))]
                         (str object))))
        literal (start (async
                        (await (immediate nil))
                        #?(:clj [source] :cljs [(aget #js [source] 0)])))]
    (is (= [[:ok ":source:resumed"]] @method))
    (is (= [[:ok [:source]]] @literal))))

#?(:clj
   (deftest type-hinted-locals-retain-their-metadata
     (let [result (start
                   (async
                    (let [^boolean flag (identity true)
                          ^String text (identity "test")]
                      (await (immediate nil))
                      (when flag (.substring text 1)))))]
       (is (= [[:ok "est"]] @result)))))

#?(:cljs
   (do
     (defprotocol Counter
       (change-counter [counter park]))
     (deftype LiveCounter [^:mutable value]
       Counter
       (change-counter [_ park]
         (async
          (let [increment (await park)]
            (set! value (+ value increment))
            value))))
     (deftest resumed-methods-read-and-write-the-live-receiver
       (let [parked (atom nil)
             counter (LiveCounter. 0)
             result (start (change-counter counter (fn [r _] (reset! parked r))))]
         (with-trampoline (@parked 4))
         (with-trampoline (@parked 9))
         (is (= [[:ok 4] [:ok 13]] @result))))))

(deftest long-chain-of-immediately-resolved-effects
  (let [calls (atom 0)
        result (start (immediate-chain 256
                                       (fn [r _]
                                         (swap! calls inc)
                                         (r nil))))]
    (is (= 256 @calls))
    (is (= [[:ok :done]] @result))))
