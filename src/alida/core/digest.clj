(ns alida.core.digest
  (:import [java.math BigInteger]
           [java.security MessageDigest]))

(defn sha-256
  [s]
  (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                        (.getBytes (or s "") "UTF-8"))]
    (format "%064x" (BigInteger. 1 digest))))
