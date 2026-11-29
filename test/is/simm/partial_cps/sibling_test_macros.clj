(ns is.simm.partial-cps.sibling-test-macros
  (:require [is.simm.partial-cps.async]))

(defmacro immediate-chain [n operation]
  `(is.simm.partial-cps.async/async
    ~@(repeat n `(is.simm.partial-cps.async/await ~operation))
    :done))

(defmacro wide-frame [park]
  (let [locals (repeatedly 24 #(gensym "local"))]
    `(is.simm.partial-cps.async/async
      (let [~(vec locals) (vec (range 24))
            result# (is.simm.partial-cps.async/await ~park)]
        [result# ~@locals]))))

(defmacro implicit-local []
  'hidden)

(defmacro wide-loop [park]
  (let [closed (repeatedly 24 #(gensym "closed"))
        iteration (repeatedly 20 #(gensym "iteration"))]
    `(is.simm.partial-cps.async/async
      (let [~(vec closed) (vec (range 24))]
        (loop [~@(interleave iteration (range))]
          (if (zero? ~(first iteration))
            (recur (is.simm.partial-cps.async/await ~park) ~@(rest iteration))
            [~@iteration ~@closed]))))))
