(ns benchmark.core
  (:require [benchmark.clj.fnv1a :refer [fnv1a]])
  (:import [java.security SecureRandom]
           [benchmark.java FNV1A]))

(comment
  (fnv1a (.getBytes "hello")) ; => 1335831723
  (FNV1A/fnv1a (.getBytes "hello")) ; => 1335831723
  )

(defn fnv1a-clj [b] (fnv1a b))
(defn fnv1a-java [b] (FNV1A/fnv1a b))

(defn benchmark-fnv1a
  [fnv1a-fn]
  (let [b (byte-array (* 1024 1024 1024))]
    (-> (SecureRandom.) (.nextBytes b))
    (time (fnv1a-fn b))))
