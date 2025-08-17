(ns benchmark.clj.fnv1a)

(defn fnv1a
  [b]
  (let [init 0x811c9dc5
        prime 0x01000193
        mask 0xffffffff
        b (bytes b)
        c (alength b)]
    (loop [i 0 r init]
      (if (= i c)
        r
        (recur (inc i) (bit-and mask (* prime (bit-xor r (aget b i)))))))))

^:rct/test
(comment
  (fnv1a (.getBytes "hello")) ; => 1335831723
  )
