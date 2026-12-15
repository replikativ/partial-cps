(ns is.simm.partial-cps.closure-boundaries-test
  (:refer-clojure :exclude [await])
  (:require #?(:clj [clojure.test :refer [deftest is]]
               :cljs [cljs.test :refer-macros [deftest is]])
            [is.simm.partial-cps.async :as a :refer [await]]
            #?(:clj [is.simm.partial-cps.boundary-macros :refer [await-when-bound hidden-await rejection]]))
  #?(:cljs (:require-macros [is.simm.partial-cps.boundary-macros :refer [await-when-bound hidden-await rejection]])))

(defn ready [x] (fn [resolve _reject] (resolve x)))

(defn immediate [task]
  (let [result (atom ::pending)]
    (task #(reset! result %) #(reset! result %))
    @result))

(deftest core-doseq-and-pure-laziness
  (is (= [[0 0] [0 2] [1 0] [1 2]]
         (immediate
          (a/async
           (let [seen (atom [])]
             (doseq [x [0 1] y (range 5) :let [v y] :when (even? v) :while (< v 3)]
               (swap! seen conj (await (ready [x y]))))
             @seen)))))
  (is (= [4]
         (immediate
          (a/async
           (let [seen (atom [])]
             (doseq [x (await (ready [1 2 3 4]))
                     :let [v (await (ready (* 2 x)))]
                     :when (await (ready (even? x)))
                     :while (await (ready (< x 4)))]
               (swap! seen conj (await (ready v))))
             @seen)))))
  (is (= '(1 2 3) (immediate (a/async (take 3 (map inc (range)))))))
  (is (= :custom
         (immediate (a/async
                     (let [mapv (fn [_f _xs] :custom)]
                       (mapv inc [1 2]))))))
  (is (= [1 2]
         (mapv immediate (immediate (a/async
                                     (mapv (fn [x] (a/async (await (ready x)))) [1 2])))))))

(deftest pure-callback-bindings-and-quoted-data
  (is (= [2] (vec (immediate (a/async (map (fn [await] (await 1)) [inc]))))))
  (is (= ['(a/await x)]
         (vec (immediate (a/async (map (fn [x] '(a/await x)) [1])))))))

#?(:cljs
   (deftest closure-diagnostics-on-clojurescript
     (is (= :is.simm.partial-cps.ioc/unsupported-suspension
            (rejection (mapv (fn [x] (await x)) []))))
     (is (= :is.simm.partial-cps.ioc/unsupported-suspension
            (rejection (mapv (fn [x] (hidden-await x)) []))))))

(deftest macro-effects-follow-sequential-binding-scope
  (is (= :body (immediate (a/async (let [x :body] (await-when-bound x (ready x)))))))
  (is (= [:unbound 2 3 :unbound]
         (immediate
          (a/async
           [(let [x (await-when-bound x (ready :wrong))] x)
            (let [x 1 y (await-when-bound x (ready (inc x)))] y)
            (let [[x] [2] y (await-when-bound x (ready (inc x)))] y)
            (await-when-bound x (ready :wrong))]))))
  (is (= 3 (immediate (a/async (let [x (await (ready 2))]
                                 (await-when-bound x (ready (inc x)))))))))

(deftest macro-effects-follow-loop-and-handler-scope
  (is (= 2 (immediate (a/async (loop [x 0]
                                 (if (< x 2)
                                   (recur (await-when-bound x (ready (inc x))))
                                   x))))))
  (is (= 3 (immediate (a/async (loop [x 2 y (await-when-bound x (ready (inc x)))] y)))))
  (is (= :caught (immediate (a/async
                             (try (throw (ex-info "expected" {}))
                                  (catch #?(:clj Exception :cljs :default) err
                                    (await-when-bound err (ready :caught))))))))
  (is (= 4 (immediate (a/async (letfn [(f [n] (inc n))]
                                 (await-when-bound f (ready (f 3)))))))))

(deftest scope-dependent-suspension-in-a-callback-is-rejected
  (is (= :is.simm.partial-cps.ioc/unsupported-suspension
         (rejection (fn [x] (await-when-bound x (ready x))))))
  (is (nil? (rejection (fn [y] (await-when-bound x (ready y)))))))
