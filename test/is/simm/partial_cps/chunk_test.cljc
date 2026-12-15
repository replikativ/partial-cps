(ns is.simm.partial-cps.chunk-test
  (:require #?(:clj [clojure.test :refer [deftest is]]
               :cljs [cljs.test :refer-macros [deftest is]])
            [is.simm.partial-cps.sequence :as ps]))

(defn- run-now [expr]
  (let [out (atom ::pending)]
    (expr #(reset! out %) (fn [e] (throw e)))
    @out))

(deftype Page [values tail pulls]
  ps/PAsyncSeq
  (anext [_]
    (fn [ok _]
      (swap! pulls conj :single)
      (ok [(first values) (if (next values) (Page. (subvec values 1) tail pulls) tail)])))
  ps/PAsyncChunkedSeq
  (achunk-next [_]
    (fn [ok _]
      (swap! pulls conj :chunk)
      (ok [values tail]))))

(deftest vector-boundaries
  (doseq [n [0 1 31 32 33 64 65 10000]]
    (let [xs (vec (range n))]
      (is (= xs (run-now (ps/into [] xs))))
      (is (= (into [] (partition-all 7) xs)
             (run-now (ps/into [] (partition-all 7) xs))))))
  (let [xs (subvec (vec (range 70)) 3 68)
        [a b] (run-now (ps/achunk-next xs))]
    (is (= (range 3 35) a))
    (is (= (range 35 68) b))
    (is (nil? (run-now (ps/achunk-next []))))))

(deftest terminal-demand
  (let [calls (atom [])
        p (Page. [nil false 1] (Page. [2 3] (list 4) calls) calls)]
    (is (nil? (run-now (ps/first p))))
    (is (= [:single] @calls))
    (reset! calls [])
    (is (= [nil false 1 2 3 4] (run-now (ps/into [] p))))
    (is (= [:chunk :chunk] @calls))
    (doseq [n [1 3 4]]
      (reset! calls [])
      (let [done (atom 0)
            rf (fn ([acc] (swap! done inc) acc)
                 ([acc x] (conj acc x)))]
        (is (= (take n [nil false 1 2]) (run-now (ps/transduce (take n) rf [] p))))
        (is (= 1 @done))
        (is (= (if (> n 3) [:chunk :chunk] [:chunk]) @calls))))))

(deftest asynchronous-chunk-and-failure
  (let [resume (atom nil)
        answers (atom [])
        src (reify ps/PAsyncChunkedSeq
              (achunk-next [_] (fn [ok _] (reset! resume ok) nil)))]
    ((ps/into [] src) #(swap! answers conj %) #(swap! answers conj [:err %]))
    (is (empty? @answers))
    (@resume [[1 2] (list 3)])
    (is (= [[1 2 3]] @answers)))
  (let [err (ex-info "read failed" {})
        bad (reify ps/PAsyncChunkedSeq
              (achunk-next [_] (fn [_ fail] (fail err))))]
    (doseq [expr [(ps/into [] bad)
                  (ps/into [] (map (fn [_] (throw err))) [1 2])]]
      (let [result (atom nil)]
        (expr #(reset! result %) #(reset! result %))
        (is (identical? err @result))))))

(deftest lazy-input-stops-without-forcing-tail
  (let [xs (lazy-seq (cons 1 (lazy-seq (throw (ex-info "overread" {})))))]
    (is (= [1] (run-now (ps/into [] (take 1) xs))))))

(deftest element-source-can-switch-to-chunks
  (let [calls (atom [])
        src (reify ps/PAsyncSeq
              (anext [_] (fn [ok _] (ok [0 (Page. [1 2] nil calls)]))))]
    (is (= [0 1 2] (run-now (ps/into [] src))))
    (is (= [:chunk] @calls))))

(deftest empty-chunk-rejected
  (let [result (atom nil)]
    ((ps/into [] (Page. [] nil (atom []))) #(reset! result %) #(reset! result %))
    (is (= "achunk-next returned an empty chunk" (ex-message @result)))))

(deftest reduce-chunk-contract
  (let [chunk (subvec [:before nil false 3 :after] 1 4)]
    (is (= [:seed nil false 3] (ps/reduce-chunk conj [:seed] chunk)))
    (doseq [stop [1 2 3]]
      (let [visited (atom [])
            marker (reduced false)
            step (fn [acc x]
                   (swap! visited conj x)
                   (if (= stop (count @visited)) marker acc))]
        (is (identical? marker (ps/reduce-chunk step nil chunk)))
        (is (= (take stop chunk) @visited)))))
  (is (thrown-with-msg? #?(:clj Exception :cljs js/Error) #"empty chunk"
                        (ps/reduce-chunk conj [] []))))

(deftest chunk-partition-independence
  (let [xs (vec (range 137))
        xf (comp (filter odd?) (map inc) (take 41) (partition-all 6))]
    (doseq [size [1 2 7 31 32 33 128 137]]
      (let [calls (atom [])
            pages (reduce (fn [tail vs] (Page. (vec vs) tail calls))
                          nil (reverse (partition-all size xs)))]
        (is (= (into [] xf xs) (run-now (ps/into [] xf pages))))
        ;; The 41st odd input is 81. No further page may be requested.
        (is (= (inc (quot 81 size)) (count @calls)))))))
