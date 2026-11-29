(ns is.simm.partial-cps.aot-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [is.simm.partial-cps.async])
  (:import [clojure.lang Compiler DynamicClassLoader RT]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- compile-fixture [body]
  (let [root (.toFile (Files/createTempDirectory "partial-cps-aot-" (make-array FileAttribute 0)))
        ns-name (symbol (str "aot_probe_" (gensym)))
        source (io/file root (str ns-name ".clj"))
        classes (io/file root "classes")]
    (try
      (.mkdir classes)
      (spit source (str (pr-str (list 'ns ns-name
                                      '(:refer-clojure :exclude [await])
                                      '(:require [is.simm.partial-cps.async :refer [async await]])))
                        "\n" (pr-str (list 'defn 'run '[operation] (cons 'async body)))))
      (with-open [loader (DynamicClassLoader. (RT/baseLoader))]
        (.addURL loader (.toURL (.toURI root)))
        (with-bindings {Compiler/LOADER loader #'*compile-path* (.getPath classes)}
          (compile ns-name)))
      (let [leaves (for [f (file-seq classes) :when (.isFile f)] (.getName f))]
        (apply max (map #(alength (.getBytes ^String % "UTF-8")) leaves)))
      (finally
        (when (find-ns ns-name) (remove-ns ns-name))
        (doseq [f (reverse (file-seq root))]
          (io/delete-file f))))))

(deftest sequential-effects-have-bounded-aot-class-names
  (doseq [n [64 128]]
    (testing (str n " sequential effects")
      (is (< (compile-fixture (concat (repeat n '(await operation)) [:done])) 140)))))

(deftest sequential-regions-have-bounded-aot-class-names
  (let [region '(try
                  (binding [*print-length* 4]
                    (loop [n 0]
                      (when (< n 2)
                        (await operation)
                        (recur (inc n)))))
                  (catch Exception _ (await operation))
                  (finally (await operation)))]
    (is (< (compile-fixture (concat (repeat 24 region) [:done])) 140))))

(deftest wide-continuation-captures-one-frame
  (let [locals (mapv #(symbol (str "value" %)) (range 260))
        body [(list 'let [locals '(vec (range 260))
                          'resumed '(await operation)]
                    (into ['resumed] locals))]]
    (is (< (compile-fixture body) 140))))
