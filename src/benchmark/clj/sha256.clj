(ns benchmark.clj.sha256)

(defmacro t0
  [x]
  `(let [x# (bit-and 0xffffffff ~x)]
     (bit-xor
      (bit-or
       (bit-shift-right x# 7)
       (bit-shift-left x# ~(- 32 7)))
      (bit-or
       (bit-shift-right x# 18)
       (bit-shift-left x# ~(- 32 18)))
      (bit-shift-right x# 3))))

(defmacro t1
  [x]
  `(let [x# (bit-and 0xffffffff ~x)]
     (bit-xor
      (bit-or
       (bit-shift-right x# 17)
       (bit-shift-left x# ~(- 32 17)))
      (bit-or
       (bit-shift-right x# 19)
       (bit-shift-left x# ~(- 32 19)))
      (bit-shift-right x# 10))))

(defmacro s0
  [x]
  `(let [x# (bit-and 0xffffffff ~x)]
     (bit-xor
      (bit-or
       (bit-shift-right x# 2)
       (bit-shift-left x# ~(- 32 2)))
      (bit-or
       (bit-shift-right x# 13)
       (bit-shift-left x# ~(- 32 13)))
      (bit-or
       (bit-shift-right x# 22)
       (bit-shift-left x# ~(- 32 22))))))

(defmacro s1
  [x]
  `(let [x# (bit-and 0xffffffff ~x)]
     (bit-xor
      (bit-or
       (bit-shift-right x# 6)
       (bit-shift-left x# ~(- 32 6)))
      (bit-or
       (bit-shift-right x# 11)
       (bit-shift-left x# ~(- 32 11)))
      (bit-or
       (bit-shift-right x# 25)
       (bit-shift-left x# ~(- 32 25))))))

(def key-array
  (long-array [0x428a2f98 0x71374491 0xb5c0fbcf 0xe9b5dba5 0x3956c25b 0x59f111f1
               0x923f82a4 0xab1c5ed5 0xd807aa98 0x12835b01 0x243185be 0x550c7dc3
               0x72be5d74 0x80deb1fe 0x9bdc06a7 0xc19bf174 0xe49b69c1 0xefbe4786
               0x0fc19dc6 0x240ca1cc 0x2de92c6f 0x4a7484aa 0x5cb0a9dc 0x76f988da
               0x983e5152 0xa831c66d 0xb00327c8 0xbf597fc7 0xc6e00bf3 0xd5a79147
               0x06ca6351 0x14292967 0x27b70a85 0x2e1b2138 0x4d2c6dfc 0x53380d13
               0x650a7354 0x766a0abb 0x81c2c92e 0x92722c85 0xa2bfe8a1 0xa81a664b
               0xc24b8b70 0xc76c51a3 0xd192e819 0xd6990624 0xf40e3585 0x106aa070
               0x19a4c116 0x1e376c08 0x2748774c 0x34b0bcb5 0x391c0cb3 0x4ed8aa4a
               0x5b9cca4f 0x682e6ff3 0x748f82ee 0x78a5636f 0x84c87814 0x8cc70208
               0x90befffa 0xa4506ceb 0xbef9a3f7 0xc67178f2]))

(defn init
  []
  (long-array
   [0x6a09e667 0xbb67ae85 0x3c6ef372 0xa54ff53a
    0x510e527f 0x9b05688c 0x1f83d9ab 0x5be0cd19]))

(defn update
  [hash buf]
  (let [hash (longs hash)
        buf (longs buf)]
    (loop [a (aget hash 0)
           b (aget hash 1)
           c (aget hash 2)
           d (aget hash 3)
           e (aget hash 4)
           f (aget hash 5)
           g (aget hash 6)
           h (aget hash 7)
           i 0]
      (if (>= i 64)
        (do
          (aset hash 0 (unchecked-add (aget hash 0) a))
          (aset hash 1 (unchecked-add (aget hash 1) b))
          (aset hash 2 (unchecked-add (aget hash 2) c))
          (aset hash 3 (unchecked-add (aget hash 3) d))
          (aset hash 4 (unchecked-add (aget hash 4) e))
          (aset hash 5 (unchecked-add (aget hash 5) f))
          (aset hash 6 (unchecked-add (aget hash 6) g))
          (aset hash 7 (unchecked-add (aget hash 7) h)))
        (do
          (when (>= i 16)
            (let [im16 (mod i 16)]
              (aset buf im16
                    (unchecked-add (aget buf im16)
                                   (unchecked-add (aget buf (mod (- i 7) 16))
                                                  (unchecked-add
                                                   (t0 (aget buf (mod (- i 15) 16)))
                                                   (t1 (aget buf (mod (- i 2) 16)))))))))
          (let [ch (bit-xor g (bit-and e (bit-xor f g)))
                maj (bit-or (bit-and a b) (bit-and c (bit-or a b)))
                t1 (unchecked-add h
                                  (unchecked-add (s1 e)
                                                 (unchecked-add ch
                                                                (unchecked-add (aget buf (mod i 16)) (aget key i)))))
                t2 (unchecked-add (s0 a) maj)]
            (recur (unchecked-add t1 t2) a b c (unchecked-add d t1) e f g (inc i))))))))
